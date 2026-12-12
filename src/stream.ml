type options = {
  idle_timeout : float;
  call_timeout : float;
  backoff_base : float;
  backoff_cap : float;
}

let default_options =
  { idle_timeout = 60.; call_timeout = 60.; backoff_base = 0.5; backoff_cap = 30. }

let default_url = "wss://api.orderfill.trade/v1/ws"

type state = Connecting | Ready | Rejected of string | Closed
type hooks = { socket : bool -> unit; account_state : string -> string -> unit }

let no_hooks = { socket = ignore; account_state = (fun _ _ -> ()) }

type watcher = {
  data : Yojson.Safe.t list -> unit;
  ended : string -> unit;  (** The stream ended for good. *)
  restored : unit -> unit;  (** Subscribed again after a reconnect. *)
}

type watch = {
  account_id : string;
  stream : Types.stream_name;
  params : Yojson.Safe.t;
  mutable watchers : (int * watcher) list;
}

type t = {
  env : Http.env;
  token : string;
  endpoint : Http.endpoint;
  opts : options;
  hooks : hooks;
  mutable socket : Websocket.t option;
  pending : (int, (Yojson.Safe.t, Error.t) result Eio.Promise.u) Hashtbl.t;
  watching : (string, watch) Hashtbl.t;
  mutable next_id : int;
  mutable next_watcher : int;
  mutable state : state;
  changed : Eio.Condition.t;
  stop : unit Eio.Promise.t * unit Eio.Promise.u;
  mutable connected_before : bool;
}

(* Errors no retry will fix: a watch that hits one ends. *)
let final_codes = Error.[ Not_found; Forbidden; Unauthorized; Login_failed; Bad_request ]
let member = Http.member
let str name j = match member name j with `String s -> s | _ -> ""

let set_state t state =
  if t.state <> Closed then (
    t.state <- state;
    Eio.Condition.broadcast t.changed)

let is_open t = t.state = Ready

let rec ready t =
  match t.state with
  | Ready -> Ok ()
  | Rejected message -> Error (Error.make ~status:401 Unauthorized message)
  | Closed -> Error (Error.closed ())
  | Connecting ->
      Eio.Condition.await_no_mutex t.changed;
      ready t

let backoff opts attempt =
  Random.float
    (Float.min
       (opts.backoff_base *. (2. ** float_of_int (min (max (attempt - 1) 0) 16)))
       opts.backoff_cap)

let send t frame =
  match t.socket with
  | None -> false
  | Some socket -> (
      try
        Websocket.send socket (Text (Yojson.Safe.to_string frame));
        true
      with
      | Eio.Cancel.Cancelled _ as ex -> raise ex
      | _ -> false)

let call t meth params =
  let id = t.next_id in
  t.next_id <- id + 1;
  let outcome =
    t.env.timeout t.opts.call_timeout (fun () ->
        match ready t with
        | Error _ as e -> e
        | Ok () ->
            let promise, resolver = Eio.Promise.create () in
            Hashtbl.replace t.pending id resolver;
            let frame =
              `Assoc
                [
                  ("jsonrpc", `String "2.0");
                  ("id", `Int id);
                  ("method", `String meth);
                  ("params", params);
                ]
            in
            if send t frame then Eio.Promise.await promise
            else (
              Hashtbl.remove t.pending id;
              Error (Error.network "not connected")))
  in
  match outcome with
  | Some answer -> answer
  | None ->
      Hashtbl.remove t.pending id;
      Error (Error.make Timeout (meth ^ " had no answer"))

(* The server names a subscription the same way, so updates route back here. *)
let key_of account_id stream params =
  let name = Types.stream_name_to_string stream in
  match member "symbol" params with
  | `String symbol -> Printf.sprintf "%s:%s:%s" account_id name symbol
  | _ -> Printf.sprintf "%s:%s" account_id name

let subscribe_call (w : watch) =
  `Assoc
    [
      ("accountId", `String w.account_id);
      ("stream", `String (Types.stream_name_to_string w.stream));
      ("params", w.params);
    ]

(* The watcher is registered before the call goes out, so an update that arrives in that
   window is not dropped. The same stream twice shares one subscription. *)
let subscribe t ~account_id stream params watcher =
  let key = key_of account_id stream params in
  let id = t.next_watcher in
  t.next_watcher <- id + 1;
  match Hashtbl.find_opt t.watching key with
  | Some existing ->
      existing.watchers <- existing.watchers @ [ (id, watcher) ];
      Ok (key, id)
  | None -> (
      let watch = { account_id; stream; params; watchers = [ (id, watcher) ] } in
      Hashtbl.replace t.watching key watch;
      match call t "subscribe" (subscribe_call watch) with
      | Ok _ -> Ok (key, id)
      | Error e ->
          Hashtbl.remove t.watching key;
          Error e)

(* Remove a watcher without telling the server. True when it was the last on its stream. *)
let detach t key id =
  match Hashtbl.find_opt t.watching key with
  | None -> false
  | Some watch ->
      watch.watchers <- List.filter (fun (i, _) -> i <> id) watch.watchers;
      if watch.watchers = [] then (
        Hashtbl.remove t.watching key;
        true)
      else false

let unwatch t key id =
  if detach t key id && is_open t then
    ignore (call t "unsubscribe" (`Assoc [ ("subscription", `String key) ]))

(* Subscribe a live watch again from scratch: a tick feed gone silent while its account is up. *)
let resubscribe t key =
  match Hashtbl.find_opt t.watching key with
  | None -> Ok ()
  | Some watch ->
      ignore (call t "unsubscribe" (`Assoc [ ("subscription", `String key) ]));
      Result.map ignore (call t "subscribe" (subscribe_call watch))

let ended t key reason =
  match Hashtbl.find_opt t.watching key with
  | None -> ()
  | Some watch ->
      Hashtbl.remove t.watching key;
      List.iter (fun (_, w) -> w.ended reason) watch.watchers

let fail_pending t error =
  let waiting = Hashtbl.fold (fun _ r acc -> r :: acc) t.pending [] in
  Hashtbl.reset t.pending;
  List.iter (fun r -> Eio.Promise.resolve r (Error error)) waiting

let close t =
  if t.state <> Closed then (
    t.state <- Closed;
    Eio.Condition.broadcast t.changed;
    Hashtbl.reset t.watching;
    (match t.socket with
    | Some socket -> ( try Websocket.send socket Close with _ -> ())
    | None -> ());
    fail_pending t (Error.closed ());
    Eio.Promise.resolve (snd t.stop) ())

let answer t frame =
  match member "id" frame with
  | `Int id -> (
      match Hashtbl.find_opt t.pending id with
      | None -> ()
      | Some resolver ->
          Hashtbl.remove t.pending id;
          let outcome =
            match member "error" frame with
            | `Null -> Ok (member "result" frame)
            | error ->
                let data = member "data" error in
                Error
                  (Error.make
                     ~status:(match member "status" data with `Int s -> s | _ -> 0)
                     ?details:(match member "details" data with `Null -> None | d -> Some d)
                     (Error.code_of_string
                        (match member "error" data with `String s -> s | _ -> "internal"))
                     (match member "message" error with `String s -> s | _ -> "call failed"))
          in
          Eio.Promise.resolve resolver outcome)
  | _ -> ()

(* Subscribe one watch again after a reconnect. A failure a retry can fix is retried on the
   reconnect schedule; only a final one ends the watch. *)
let rec restore t key attempt =
  match Hashtbl.find_opt t.watching key with
  | None -> ()
  | Some watch -> (
      match call t "subscribe" (subscribe_call watch) with
      | Ok _ -> (
          match Hashtbl.find_opt t.watching key with
          | Some watch -> List.iter (fun (_, w) -> w.restored ()) watch.watchers
          | None -> ())
      | Error e when List.mem e.code final_codes -> ended t key (Error.code_to_string e.code)
      (* The socket dropped again, or the client closed: the next ready restores everything. *)
      | Error { code = Network | Closed; _ } -> ()
      | Error _ ->
          t.env.sleep (backoff t.opts (attempt + 1));
          restore t key (attempt + 1))

let handle t ~sw ~attempt frame =
  let params = member "params" frame in
  match member "method" frame with
  | `String "connection.ready" ->
      attempt := 0;
      set_state t Ready;
      t.hooks.socket true;
      if t.connected_before then
        Hashtbl.fold (fun key _ acc -> key :: acc) t.watching []
        |> List.iter (fun key -> Eio.Fiber.fork ~sw (fun () -> restore t key 0))
      else t.connected_before <- true
  | `String "connection.rejected" ->
      (* A bad key will not fix itself: stop retrying and say why. *)
      set_state t (Rejected (match member "message" params with `String m -> m | _ -> "rejected"))
  | `String "stream.data" -> (
      match Hashtbl.find_opt t.watching (str "subscription" params) with
      | None -> ()
      | Some watch ->
          let items = match member "items" params with `List items -> items | _ -> [] in
          List.iter (fun (_, w) -> w.data items) watch.watchers)
  | `String "stream.end" ->
      ended t (str "subscription" params)
        (match member "reason" params with `String r -> r | _ -> "ended")
  | `String "account.status" -> t.hooks.account_state (str "accountId" params) (str "state" params)
  | `String _ -> () (* heartbeat, and notifications this version does not know *)
  | _ -> answer t frame

(* One connection, from the auth message to whatever ends it. *)
let session t ~sw ~attempt socket =
  t.socket <- Some socket;
  let auth =
    `Assoc
      [
        ("jsonrpc", `String "2.0");
        ("method", `String "auth");
        ("params", `Assoc [ ("token", `String t.token) ]);
      ]
  in
  (* The key goes in the first message, never the URL, which proxies log. *)
  ignore (send t auth);
  let idle = if t.opts.idle_timeout <= 0. then 86_400. *. 365. else t.opts.idle_timeout in
  let rec loop () =
    (* Hearing nothing at all means the socket is dead without knowing it. The server's
       heartbeat means a quiet market still counts as hearing something. *)
    match t.env.timeout idle (fun () -> Websocket.receive socket) with
    | None | Some Close -> ()
    | Some (Ping payload) ->
        (try Websocket.send socket (Pong payload) with
        | Eio.Cancel.Cancelled _ as ex -> raise ex
        | _ -> ());
        loop ()
    | Some (Pong _ | Binary _) -> loop ()
    | Some (Text text) -> (
        (match Yojson.Safe.from_string text with
        | frame -> handle t ~sw ~attempt frame
        | exception Yojson.Json_error _ -> ());
        match t.state with Rejected _ | Closed -> () | _ -> loop ())
  in
  (try loop () with Eio.Cancel.Cancelled _ as ex -> raise ex | _ -> ());
  t.socket <- None;
  Websocket.close socket;
  fail_pending t (Error.network "connection closed");
  match t.state with
  | Rejected _ | Closed -> ()
  | _ ->
      set_state t Connecting;
      t.hooks.socket false

let run t =
  Eio.Switch.run @@ fun sw ->
  let attempt = ref 0 in
  let rec loop () =
    (match Websocket.connect t.env t.endpoint with
    | socket -> session t ~sw ~attempt socket
    | exception (Eio.Cancel.Cancelled _ as ex) -> raise ex
    | exception _ -> ());
    match t.state with
    | Rejected _ | Closed -> ()
    | _ ->
        incr attempt;
        t.env.sleep (backoff t.opts !attempt);
        loop ()
  in
  loop ()

let start ?(options = default_options) ?(hooks = no_hooks) (env : Http.env) ~token ~url =
  let t =
    {
      env;
      token;
      endpoint = Http.parse_url url;
      opts = options;
      hooks;
      socket = None;
      pending = Hashtbl.create 16;
      watching = Hashtbl.create 16;
      next_id = 1;
      next_watcher = 1;
      state = Connecting;
      changed = Eio.Condition.create ();
      stop = Eio.Promise.create ();
      connected_before = false;
    }
  in
  Eio.Fiber.fork_daemon ~sw:env.sw (fun () ->
      (* Closing cancels whatever the loop is doing: a connect, a read, or a backoff sleep. *)
      Eio.Fiber.first (fun () -> run t) (fun () -> Eio.Promise.await (fst t.stop));
      (match t.socket with Some socket -> Websocket.close socket | None -> ());
      `Stop_daemon);
  t

let open_ ?options ~sw ~env ~token ?(url = default_url) () =
  let t = start ?options (Http.env_of ~sw ~net:env#net ~clock:env#clock) ~token ~url in
  match ready t with
  | Ok () -> Ok t
  | Error e ->
      close t;
      Error e

type subscription = {
  owner : t;
  key : string;
  id : int;
  batches : Yojson.Safe.t list Queue.t;
  arrived : Eio.Condition.t;
  mutable over : bool;
}

let watch t ~account_id ?symbol ?interval_ms stream =
  if stream = Types.Ticks && symbol = None then
    Error (Error.make ~status:400 Bad_request "the ticks stream needs a symbol")
  else
    let params =
      `Assoc
        ((match symbol with Some s -> [ ("symbol", `String s) ] | None -> [])
        @ match interval_ms with Some ms -> [ ("intervalMs", `Int ms) ] | None -> [])
    in
    let batches = Queue.create () and arrived = Eio.Condition.create () in
    let sub = ref None in
    let finish _ =
      Option.iter (fun s -> s.over <- true) !sub;
      Eio.Condition.broadcast arrived
    in
    let watcher =
      {
        data =
          (fun items ->
            Queue.push items batches;
            Eio.Condition.broadcast arrived);
        ended = finish;
        restored = ignore;
      }
    in
    match subscribe t ~account_id stream params watcher with
    | Error e -> Error e
    | Ok (key, id) ->
        let s = { owner = t; key; id; batches; arrived; over = false } in
        sub := Some s;
        Ok s

let rec next s =
  match Queue.take_opt s.batches with
  | Some batch -> Some batch
  | None ->
      if s.over || s.owner.state = Closed then None
      else (
        Eio.Condition.await_no_mutex s.arrived;
        next s)

let stop s =
  s.over <- true;
  Eio.Condition.broadcast s.arrived;
  unwatch s.owner s.key s.id
