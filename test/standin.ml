(* A stand-in OrderFill for the tests: REST and the WebSocket on one port, scripted by each
   test. It records what it was sent, so a test can assert on the bytes that left the SDK. *)

module Ws = Orderfill__Websocket

type json = Yojson.Safe.t
type request = { meth : string; target : string; headers : (string * string) list; body : json }

type reply =
  | Reply of int * (string * string) list * json
  | Raw of string  (** Bytes to write as they are. *)
  | Drop  (** Close the connection without answering. *)
  | Reply_then_close of int * json  (** Answer as if the connection stays open, then close it. *)

type socket = { send : json -> unit; drop : unit -> unit }

type t = {
  port : int;
  mutable handler : request -> reply;
  mutable requests : request list;  (** Newest first. *)
  mutable connections : int;  (** TCP connections accepted for REST. *)
  mutable sockets : socket list;  (** Live WebSockets, newest first. *)
  mutable socket_count : int;  (** WebSockets ever opened. *)
  mutable socket_targets : string list;
  mutable frames : json list;  (** Frames received over the socket, newest first. *)
  mutable on_frame : t -> socket -> json -> unit;
}

let base t = Printf.sprintf "http://127.0.0.1:%d/v1" t.port
let ok body = Reply (200, [], body)

let error ?(headers = []) status code message =
  Reply (status, headers, `Assoc [ ("error", `String code); ("message", `String message) ])

let member name (j : json) : json =
  match j with `Assoc f -> Option.value (List.assoc_opt name f) ~default:`Null | _ -> `Null

let header (r : request) name = List.assoc_opt name r.headers
let requests t = List.rev t.requests
let frames t = List.rev t.frames

let methods_seen t =
  List.filter_map
    (fun f -> match member "method" f with `String m -> Some m | _ -> None)
    (frames t)

(* What a real server does with the frames every test needs: accept the key, and say yes
   to subscribe and unsubscribe. *)
let default_frame _t socket frame =
  let result r =
    socket.send (`Assoc [ ("jsonrpc", `String "2.0"); ("id", member "id" frame); ("result", r) ])
  in
  match member "method" frame with
  | `String "auth" ->
      socket.send
        (`Assoc
           [
             ("jsonrpc", `String "2.0");
             ("method", `String "connection.ready");
             ("params", `Assoc []);
           ])
  | `String "subscribe" -> result (`Assoc [ ("alreadySubscribed", `Bool false) ])
  | `String "unsubscribe" -> result (`Assoc [])
  | _ -> ()

let reason = function
  | 200 -> "OK"
  | 201 -> "Created"
  | 101 -> "Switching Protocols"
  | n when n >= 500 -> "Server Error"
  | _ -> "Error"

let read_request reader =
  let open Eio.Buf_read in
  match String.split_on_char ' ' (line reader) with
  | [ meth; target; _ ] ->
      let rec headers acc =
        match line reader with
        | "" -> acc
        | l ->
            let i = String.index l ':' in
            headers
              (( String.lowercase_ascii (String.sub l 0 i),
                 String.trim (String.sub l (i + 1) (String.length l - i - 1)) )
              :: acc)
      in
      let headers = headers [] in
      let length =
        Option.value
          (Option.bind (List.assoc_opt "content-length" headers) int_of_string_opt)
          ~default:0
      in
      let body = if length = 0 then `Null else Yojson.Safe.from_string (take length reader) in
      { meth; target; headers; body }
  | _ -> failwith "bad request line"

let serve_socket t flow reader (r : request) =
  let key = Option.get (header r "sec-websocket-key") in
  Eio.Flow.copy_string
    (Printf.sprintf
       "HTTP/1.1 101 Switching Protocols\r\n\
        Upgrade: websocket\r\n\
        Connection: Upgrade\r\n\
        Sec-WebSocket-Accept: %s\r\n\
        \r\n"
       (Ws.accept_for key))
    flow;
  let socket =
    {
      send =
        (fun j ->
          try Eio.Flow.copy_string (Ws.encode ~mask:false (Text (Yojson.Safe.to_string j))) flow
          with _ -> ());
      drop = (fun () -> try Eio.Flow.shutdown flow `All with _ -> ());
    }
  in
  t.sockets <- socket :: t.sockets;
  t.socket_count <- t.socket_count + 1;
  t.socket_targets <- r.target :: t.socket_targets;
  let frames = Ws.reader reader in
  let rec loop () =
    match Ws.read frames with
    | Text text ->
        let frame = Yojson.Safe.from_string text in
        t.frames <- frame :: t.frames;
        t.on_frame t socket frame;
        loop ()
    | Close -> ()
    | _ -> loop ()
  in
  (try loop () with _ -> ());
  t.sockets <- List.filter (fun s -> s != socket) t.sockets

let serve t flow =
  let reader = Eio.Buf_read.of_flow ~max_size:(1024 * 1024) flow in
  let counted = ref false in
  let rec loop () =
    let r = read_request reader in
    if header r "upgrade" = Some "websocket" then serve_socket t flow reader r
    else (
      if not !counted then (
        counted := true;
        t.connections <- t.connections + 1);
      t.requests <- r :: t.requests;
      let write status headers body =
        let body = Yojson.Safe.to_string body in
        let extra =
          String.concat "" (List.map (fun (k, v) -> Printf.sprintf "%s: %s\r\n" k v) headers)
        in
        Eio.Flow.copy_string
          (Printf.sprintf
             "HTTP/1.1 %d %s\r\nContent-Type: application/json\r\n%sContent-Length: %d\r\n\r\n%s"
             status (reason status) extra (String.length body) body)
          flow
      in
      match t.handler r with
      | Drop -> ()
      | Raw bytes ->
          Eio.Flow.copy_string bytes flow;
          loop ()
      | Reply_then_close (status, body) -> write status [] body
      | Reply (status, headers, body) ->
          write status headers body;
          loop ())
  in
  try loop () with _ -> ()

let start ~sw ~net =
  let listening =
    Eio.Net.listen ~sw ~backlog:32 ~reuse_addr:true net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr listening with `Tcp (_, port) -> port | _ -> failwith "no port"
  in
  let t =
    {
      port;
      handler = (fun _ -> error 404 "not_found" "nothing here");
      requests = [];
      connections = 0;
      sockets = [];
      socket_count = 0;
      socket_targets = [];
      frames = [];
      on_frame = default_frame;
    }
  in
  Eio.Fiber.fork_daemon ~sw (fun () ->
      let rec accept () =
        Eio.Net.accept_fork ~sw listening ~on_error:ignore (fun flow _ -> serve t flow);
        accept ()
      in
      accept ());
  t

(* Push a notification to every live socket. *)
let notify t meth params =
  List.iter
    (fun s ->
      s.send (`Assoc [ ("jsonrpc", `String "2.0"); ("method", `String meth); ("params", params) ]))
    t.sockets

let stream_data t ~subscription ~stream items =
  notify t "stream.data"
    (`Assoc
       [
         ("subscription", `String subscription); ("stream", `String stream); ("items", `List items);
       ])

let drop_sockets t = List.iter (fun s -> s.drop ()) t.sockets
