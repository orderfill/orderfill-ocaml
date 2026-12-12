open Types

type state = Core.account_state = Connecting | Ready | Degraded | Reconnecting | Stale | Failed

let state_to_string = function
  | Connecting -> "connecting"
  | Ready -> "ready"
  | Degraded -> "degraded"
  | Reconnecting -> "reconnecting"
  | Stale -> "stale"
  | Failed -> "failed"

type t = {
  handle : Account.t;
  core : Core.account_core;
  mutable account : Types.account;
  notice : string option;
  created : bool;
}

type _ stream =
  | Positions : position list stream
  | Orders : order list stream
  | Executions : execution stream
  | Account : account_snapshot stream

let make (client : Core.t) (added : connect_result) =
  let core : Core.account_core =
    { id = added.account.id; state = Connecting; session = "READY"; listeners = []; feeds = [] }
  in
  {
    handle = Account.make client added.account.id ~socket:(client.transport = Auto);
    core;
    account = added.account;
    notice = added.notice;
    created = added.created;
  }

let handle t = t.handle
let id t = Account.id t.handle
let core t = t.core
let set_account t account = t.account <- account
let account t = t.account
let notice t = t.notice
let created t = t.created
let state t = t.core.state
let on_state t listener = t.core.listeners <- t.core.listeners @ [ listener ]

let close t =
  Core.stop_feeds t.core;
  Core.forget (Account.client t.handle) t.core

let now_ms (client : Core.t) = int_of_float (client.env.now () *. 1000.)

(* One live feed over the client's socket. [decode] turns a batch into the items to queue. *)
let feed (type a) t name params ~latest ~(decode : Yojson.Safe.t list -> a list) :
    (a Feed.t, Error.t) result =
  let client = Account.client t.handle in
  match Core.socket client with
  | Error e -> Error e
  | Ok socket -> (
      let env = client.env in
      let feed = Feed.create ~sw:env.sw ~latest in
      let last_heard = ref (env.now ()) in
      let silent = ref false in
      (* Fill ids already delivered, and the newest fill's time, for catching up after a gap. *)
      let seen : (string, unit) Hashtbl.t = Hashtbl.create 64 and newest = ref 0 in
      let push items =
        if not (Feed.ended feed) then (
          last_heard := env.now ();
          if !silent then (
            silent := false;
            if t.core.state = Stale then Core.set_state t.core (Core.session_state t.core));
          let items =
            if name <> Types.Executions then items
            else (
              if Hashtbl.length seen > 5_000 then Hashtbl.reset seen;
              List.filter
                (fun item ->
                  match Http.member "id" item with
                  | `String id ->
                      (match Http.member "at" item with
                      | `Int at -> newest := max !newest at
                      | _ -> ());
                      if Hashtbl.mem seen id then false
                      else (
                        Hashtbl.replace seen id ();
                        true)
                  | _ -> true)
                items)
          in
          match decode items with
          | decoded -> List.iter (Feed.push feed) decoded
          | exception (Eio.Cancel.Cancelled _ as ex) -> raise ex
          | exception _ -> ())
      in
      let restored () =
        last_heard := env.now ();
        (* Fills while the connection was down were never pushed: read them. *)
        if name = Types.Executions then
          Eio.Fiber.fork_daemon ~sw:env.sw (fun () ->
              let from = if !newest > 0 then !newest else now_ms client - 3_600_000 in
              (match Account.executions (Account.rest t.handle) ~from:(string_of_int from) () with
              | Ok missed -> push (List.map yojson_of_execution missed)
              | Error _ -> ());
              `Stop_daemon)
      in
      let watcher : Stream.watcher =
        { data = push; ended = (fun _ -> Feed.finish feed); restored }
      in
      match Stream.subscribe socket ~account_id:(Account.id t.handle) name params watcher with
      | Error e -> Error e
      | Ok (key, watcher_id) ->
          if Feed.ended feed then ignore (Stream.detach socket key watcher_id)
          else Feed.set_release feed (fun () -> Stream.unwatch socket key watcher_id);
          (* A silent tick feed while the account is up is subscribed again, once per window. *)
          let window = client.stale_after in
          if name = Types.Ticks && window > 0. then
            Eio.Fiber.fork_daemon ~sw:env.sw (fun () ->
                let rec watch () =
                  if Feed.ended feed then `Stop_daemon
                  else
                    let quiet = env.now () -. !last_heard in
                    if quiet < window then (
                      env.sleep (window -. quiet);
                      watch ())
                    else (
                      (match t.core.state with
                      | Ready | Stale ->
                          silent := true;
                          Core.set_state t.core Stale;
                          ignore (Stream.resubscribe socket key)
                      | _ -> ());
                      last_heard := env.now ();
                      watch ())
                in
                watch ());
          t.core.feeds <- (fun () -> Feed.stop feed) :: t.core.feeds;
          Ok feed)

let each f items =
  List.filter_map
    (fun item -> try Some (f item) with Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error _ -> None)
    items

let ticks t ?(latest = true) ?interval_ms symbol =
  let params =
    `Assoc
      (("symbol", `String symbol)
      :: (match interval_ms with Some ms -> [ ("intervalMs", `Int ms) ] | None -> []))
  in
  feed t Types.Ticks params ~latest ~decode:(each quote_of_yojson)

let stream (type a) t (name : a stream) : (a Feed.t, Error.t) result =
  let none = `Assoc [] in
  (* Positions and orders are one update per batch: the batch is the whole open set. *)
  match name with
  | Positions ->
      feed t Types.Positions none ~latest:false ~decode:(fun items ->
          [ each position_of_yojson items ])
  | Orders ->
      feed t Types.Orders none ~latest:false ~decode:(fun items -> [ each order_of_yojson items ])
  | Executions -> feed t Types.Executions none ~latest:false ~decode:(each execution_of_yojson)
  | Account -> feed t Types.Account none ~latest:false ~decode:(each account_snapshot_of_yojson)
