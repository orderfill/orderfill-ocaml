(* A WebSocket client (RFC 6455), just what the OrderFill socket needs: text messages,
   ping/pong, close, and fragmented messages put back together. Internal. *)

type message = Text of string | Binary of string | Ping of string | Pong of string | Close

let random_bytes n =
  Lazy.force Http.rng;
  Mirage_crypto_rng.generate n

(* One frame. A client must mask what it sends; a server must not. *)
let frame ~mask opcode payload =
  let len = String.length payload in
  let b = Buffer.create (len + 14) in
  Buffer.add_char b (Char.chr (0x80 lor opcode));
  let flag = if mask then 0x80 else 0 in
  if len < 126 then Buffer.add_char b (Char.chr (flag lor len))
  else if len < 65536 then (
    Buffer.add_char b (Char.chr (flag lor 126));
    Buffer.add_uint16_be b len)
  else (
    Buffer.add_char b (Char.chr (flag lor 127));
    Buffer.add_int64_be b (Int64.of_int len));
  if mask then (
    let key = random_bytes 4 in
    Buffer.add_string b key;
    String.iteri
      (fun i c -> Buffer.add_char b (Char.chr (Char.code c lxor Char.code key.[i land 3])))
      payload)
  else Buffer.add_string b payload;
  Buffer.contents b

let encode ~mask = function
  | Text s -> frame ~mask 0x1 s
  | Binary s -> frame ~mask 0x2 s
  | Ping s -> frame ~mask 0x9 s
  | Pong s -> frame ~mask 0xA s
  | Close -> frame ~mask 0x8 "\003\232" (* 1000: a normal close *)

type reader = { input : Eio.Buf_read.t; mutable partial : (int * Buffer.t) option }

let reader input = { input; partial = None }

let read_frame input =
  let open Eio.Buf_read in
  let b0 = Char.code (any_char input) in
  let b1 = Char.code (any_char input) in
  let len =
    match b1 land 0x7f with
    | 126 -> String.get_uint16_be (take 2 input) 0
    | 127 ->
        let n = String.get_int64_be (take 8 input) 0 in
        if Int64.compare n 0L < 0 || Int64.compare n 0x4000000L > 0 then failwith "frame too large";
        Int64.to_int n
    | n -> n
  in
  let payload =
    if b1 land 0x80 = 0 then take len input
    else
      let key = take 4 input in
      String.mapi (fun i c -> Char.chr (Char.code c lxor Char.code key.[i land 3])) (take len input)
  in
  (b0 land 0x80 <> 0, b0 land 0x0f, payload)

(* The next whole message. Control frames may arrive in the middle of a fragmented one. *)
let rec read r =
  let fin, opcode, payload = read_frame r.input in
  match opcode with
  | 0x8 -> Close
  | 0x9 -> Ping payload
  | 0xA -> Pong payload
  | 0x0 -> (
      match r.partial with
      | None -> failwith "continuation without a start"
      | Some (kind, buffer) ->
          Buffer.add_string buffer payload;
          if fin then (
            r.partial <- None;
            let whole = Buffer.contents buffer in
            if kind = 0x1 then Text whole else Binary whole)
          else read r)
  | (0x1 | 0x2) when fin -> if opcode = 0x1 then Text payload else Binary payload
  | 0x1 | 0x2 ->
      let buffer = Buffer.create (String.length payload * 2) in
      Buffer.add_string buffer payload;
      r.partial <- Some (opcode, buffer);
      read r
  | _ -> failwith "unknown frame"

let accept_for key =
  Base64.encode_string
    Digestif.SHA1.(to_raw_string (digest_string (key ^ "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")))

type t = { conn : Http.conn; frames : reader; write_lock : Eio.Mutex.t }

(* Open the connection and upgrade it. Raises on any failure. *)
let connect env (endpoint : Http.endpoint) =
  let conn = Http.connect env endpoint in
  match
    let key = Base64.encode_string (random_bytes 16) in
    let path = if endpoint.prefix = "" then "/" else endpoint.prefix in
    Eio.Flow.copy_string
      (Printf.sprintf
         "GET %s HTTP/1.1\r\n\
          Host: %s\r\n\
          Upgrade: websocket\r\n\
          Connection: Upgrade\r\n\
          Sec-WebSocket-Key: %s\r\n\
          Sec-WebSocket-Version: 13\r\n\
          User-Agent: orderfill-ocaml/1.0.0\r\n\
          \r\n"
         path (Http.host_header endpoint) key)
      conn.flow;
    let response = Http.read_response conn.reader ~head:true in
    if response.status <> 101 then
      failwith (Printf.sprintf "the socket was refused (HTTP %d)" response.status);
    if Http.header response "sec-websocket-accept" <> Some (accept_for key) then
      failwith "not a WebSocket server"
  with
  | () -> { conn; frames = reader conn.reader; write_lock = Eio.Mutex.create () }
  | exception ex ->
      Http.close_conn conn;
      raise ex

(* Frames from different fibers must not interleave. *)
let send t message =
  Eio.Mutex.use_rw ~protect:true t.write_lock (fun () ->
      Eio.Flow.copy_string (encode ~mask:true message) t.conn.flow)

let receive t = read t.frames
let close t = Http.close_conn t.conn
