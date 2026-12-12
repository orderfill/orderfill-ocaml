(* What the client, its accounts and its feeds share. Internal. *)

type trade_transport = Auto | Rest
type account_state = Connecting | Ready | Degraded | Reconnecting | Stale | Failed

(* The shared half of a connected account: the socket and OrderFill tell it things. *)
type account_core = {
  id : string;
  mutable state : account_state;
  mutable session : string;  (** The last state OrderFill reported for the account. *)
  mutable listeners : (account_state -> unit) list;
  mutable feeds : (unit -> unit) list;  (** How to stop each live feed. *)
}

type t = {
  env : Http.env;
  token : string;
  pool : Http.pool;
  max_retries : int;
  timeout : float;
  stream_url : string;
  stream_options : Stream.options;
  stale_after : float;
  transport : trade_transport;
  mutable stream : Stream.t option;
  mutable accounts : account_core list;
  mutable closed : bool;
}

let ( let* ) = Result.bind
let member = Http.member

(* A v4 UUID: the idempotency key made for every trading call that brings none. *)
let new_key () =
  let b = Bytes.of_string (Websocket.random_bytes 16) in
  Bytes.set b 6 (Char.chr (Char.code (Bytes.get b 6) land 0x0f lor 0x40));
  Bytes.set b 8 (Char.chr (Char.code (Bytes.get b 8) land 0x3f lor 0x80));
  let hex =
    String.concat "" (List.init 16 (fun i -> Printf.sprintf "%02x" (Char.code (Bytes.get b i))))
  in
  String.concat "-"
    [
      String.sub hex 0 8;
      String.sub hex 8 4;
      String.sub hex 12 4;
      String.sub hex 16 4;
      String.sub hex 20 12;
    ]

(* A JSON object from the fields that are set, so an omitted change is not sent as null. *)
let obj fields : Yojson.Safe.t =
  `Assoc (List.filter_map (fun (k, v) -> Option.map (fun v -> (k, v)) v) fields)

let str v = Option.map (fun s -> `String s) v
let num v = Option.map (fun f -> `Float f) v
let int v = Option.map (fun i -> `Int i) v
let bool v = Option.map (fun b -> `Bool b) v
let number f = Printf.sprintf "%.12g" f

(* Query parameters that are set. *)
let params fields = List.filter_map (fun (k, v) -> Option.map (fun v -> (k, v)) v) fields

let decode f json =
  match f json with
  | v -> Ok v
  | exception Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error (cause, _) ->
      Error
        (Error.network
           ("unexpected response: " ^ match cause with Failure m -> m | e -> Printexc.to_string e))
  | exception Yojson.Safe.Util.Type_error (m, _) ->
      Error (Error.network ("unexpected response: " ^ m))

let items f = function
  | `List items -> List.map f items
  | j -> Ppx_yojson_conv_lib.Yojson_conv.of_yojson_error "expected a list" j

let request t r =
  if t.closed then Error (Error.closed ())
  else Http.call t.pool ~token:t.token ~max_retries:t.max_retries ~timeout:t.timeout r

(* A call whose answer is the whole body. *)
let whole t r f =
  let* json = request t r in
  decode f json

(* A call whose answer sits under one name in the body. *)
let field t r name f =
  let* json = request t r in
  decode f (member name json)

let unit t r = Result.map ignore (request t r)

let session_state core =
  match core.session with "READY" -> Ready | "FAILED" | "EVICTED" -> Failed | _ -> Degraded

let set_state core state =
  if core.state <> state then (
    core.state <- state;
    List.iter
      (fun listener -> try listener state with Eio.Cancel.Cancelled _ as ex -> raise ex | _ -> ())
      core.listeners)

(* The client's one socket, opened by [connect] or the first feed. *)
let socket t =
  if t.closed then Error (Error.closed ())
  else
    match t.stream with
    | Some stream -> Ok stream
    | None ->
        let hooks : Stream.hooks =
          {
            socket =
              (fun up ->
                List.iter
                  (fun core -> set_state core (if up then session_state core else Reconnecting))
                  t.accounts);
            account_state =
              (fun id state ->
                List.iter
                  (fun core ->
                    if core.id = id then (
                      core.session <- state;
                      set_state core (session_state core)))
                  t.accounts);
          }
        in
        let stream =
          Stream.start ~options:t.stream_options ~hooks t.env ~token:t.token ~url:t.stream_url
        in
        t.stream <- Some stream;
        Ok stream

(* A trading call: over the socket when this account uses it and it is open, else (or when
   the socket call fails in a way retrying fixes) over REST with the same idempotency key. *)
let trade t ~socket:use_socket (ws_method, ws_params) (r : Http.request) f =
  let over_rest () = field t r "result" f in
  match t.stream with
  | Some stream when use_socket && Stream.is_open stream -> (
      match Stream.call stream ws_method ws_params with
      | Ok body -> decode f (member "result" body)
      | Error e when Error.retryable e || e.code = Closed -> over_rest ()
      | Error e -> Error e)
  | _ -> over_rest ()

let forget t core = t.accounts <- List.filter (fun c -> c != core) t.accounts

let stop_feeds core =
  let feeds = core.feeds in
  core.feeds <- [];
  List.iter (fun stop -> stop ()) feeds
