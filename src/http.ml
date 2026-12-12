(* HTTP/1.1 over connections that stay open.

   One request at a time per connection; a finished connection goes back to a small pool, so
   the next call pays no TCP or TLS handshake. Internal: the public surface is [Client]. *)

type flow = Eio.Flow.two_way_ty Eio.Resource.t
type socket = [ `Close | Eio.Flow.two_way_ty ] Eio.Resource.t

(* What the client needs from the outside world, captured once in [Client.create]. *)
type env = {
  sw : Eio.Switch.t;
  resolve : host:string -> port:int -> Eio.Net.Sockaddr.stream list;
  dial : sw:Eio.Switch.t -> Eio.Net.Sockaddr.stream -> socket;
  sleep : float -> unit;
  now : unit -> float;
  timeout : 'a. float -> (unit -> 'a) -> 'a option;  (** [None] when the time ran out. *)
}

let env_of ~sw ~net ~clock =
  {
    sw;
    resolve = (fun ~host ~port -> Eio.Net.getaddrinfo_stream ~service:(string_of_int port) net host);
    dial = (fun ~sw addr -> (Eio.Net.connect ~sw net addr :> socket));
    sleep = Eio.Time.sleep clock;
    now = (fun () -> Eio.Time.now clock);
    timeout =
      (fun seconds f ->
        match Eio.Time.with_timeout clock seconds (fun () -> Ok (f ())) with
        | Ok v -> Some v
        | Error `Timeout -> None);
  }

type endpoint = { tls : bool; host : string; port : int; prefix : string }

(* "https://api.orderfill.trade/v1" → its parts. ws:// and wss:// read the same way. *)
let parse_url url =
  let fail () = invalid_arg ("Orderfill: not a URL: " ^ url) in
  let scheme, rest =
    match String.index_opt url ':' with
    | Some i when String.length url > i + 2 && String.sub url i 3 = "://" ->
        ( String.lowercase_ascii (String.sub url 0 i),
          String.sub url (i + 3) (String.length url - i - 3) )
    | _ -> fail ()
  in
  let tls = match scheme with "https" | "wss" -> true | "http" | "ws" -> false | _ -> fail () in
  let authority, prefix =
    match String.index_opt rest '/' with
    | Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i))
    | None -> (rest, "")
  in
  let host, port =
    match String.rindex_opt authority ':' with
    | Some i when not (String.contains authority ']') -> (
        match
          int_of_string_opt (String.sub authority (i + 1) (String.length authority - i - 1))
        with
        | Some port -> (String.sub authority 0 i, port)
        | None -> fail ())
    | _ -> (authority, if tls then 443 else 80)
  in
  if host = "" then fail ();
  let prefix =
    if prefix <> "" && prefix.[String.length prefix - 1] = '/' then
      String.sub prefix 0 (String.length prefix - 1)
    else prefix
  in
  { tls; host; port; prefix }

let host_header e =
  if e.port = if e.tls then 443 else 80 then e.host else Printf.sprintf "%s:%d" e.host e.port

let rng =
  lazy
    (Random.self_init ();
     Mirage_crypto_rng_unix.use_default ())

let tls_config =
  lazy
    (Lazy.force rng;
     match Ca_certs.authenticator () with
     | Error (`Msg m) -> failwith ("no system certificates: " ^ m)
     | Ok authenticator -> (
         match Tls.Config.client ~authenticator () with
         | Ok config -> config
         | Error (`Msg m) -> failwith ("TLS setup: " ^ m)))

type conn = { flow : flow; close : unit -> unit; reader : Eio.Buf_read.t; mutable reused : bool }

let close_conn c = c.close ()

(* The broker of last resort for "which address": try each the name resolves to, in order. *)
let connect env e =
  let rec first = function
    | [] -> failwith ("could not connect to " ^ e.host)
    | addr :: rest -> (
        match env.timeout 10. (fun () -> env.dial ~sw:env.sw addr) with
        | Some raw -> raw
        | None ->
            if rest = [] then failwith ("connecting to " ^ e.host ^ " timed out") else first rest
        | exception (Eio.Io _ as ex) -> if rest = [] then raise ex else first rest)
  in
  let raw =
    match env.resolve ~host:e.host ~port:e.port with
    | [] -> failwith ("could not find " ^ e.host)
    | addrs -> first addrs
  in
  let close () = try Eio.Flow.close raw with _ -> () in
  let flow =
    if not e.tls then (raw :> flow)
    else
      try
        let host = Result.to_option (Result.bind (Domain_name.of_string e.host) Domain_name.host) in
        (Tls_eio.client_of_flow ?host (Lazy.force tls_config) raw :> flow)
      with ex ->
        close ();
        raise ex
  in
  { flow; close; reader = Eio.Buf_read.of_flow ~max_size:(64 * 1024 * 1024) flow; reused = false }

(* Percent-encode one path segment or query value: symbols such as "Volatility 75 Index" need it. *)
let encode value =
  let b = Buffer.create (String.length value) in
  String.iter
    (function
      | ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~') as c -> Buffer.add_char b c
      | c -> Printf.bprintf b "%%%02X" (Char.code c))
    value;
  Buffer.contents b

let query_string = function
  | [] -> ""
  | query -> "?" ^ String.concat "&" (List.map (fun (k, v) -> encode k ^ "=" ^ encode v) query)

type response = { status : int; headers : (string * string) list; body : string; keep : bool }

let header r name = List.assoc_opt name r.headers

let read_response reader ~head =
  let open Eio.Buf_read in
  let rec status_line () =
    let status =
      match String.split_on_char ' ' (line reader) with
      | version :: code :: _ when String.length version >= 5 && String.sub version 0 5 = "HTTP/"
        -> (
          match int_of_string_opt code with
          | Some s -> (version, s)
          | None -> failwith "bad status line")
      | _ -> failwith "bad status line"
    in
    let rec headers acc =
      match line reader with
      | "" -> List.rev acc
      | l -> (
          match String.index_opt l ':' with
          | Some i ->
              let name = String.lowercase_ascii (String.sub l 0 i) in
              let value = String.trim (String.sub l (i + 1) (String.length l - i - 1)) in
              headers ((name, value) :: acc)
          | None -> headers acc)
    in
    let headers = headers [] in
    (* 100 Continue and friends come before the real answer. *)
    if snd status >= 100 && snd status < 200 && snd status <> 101 then status_line ()
    else (status, headers)
  in
  let (version, status), headers = status_line () in
  let find name = List.assoc_opt name headers in
  let lower name = Option.map String.lowercase_ascii (find name) in
  let chunked =
    match lower "transfer-encoding" with
    | Some v -> String.ends_with ~suffix:"chunked" v
    | None -> false
  in
  let to_end = ref false in
  let body =
    if head || status = 204 || status = 304 || status = 101 then ""
    else if chunked then (
      let b = Buffer.create 4096 in
      let rec chunks () =
        let size_line = line reader in
        let hex =
          match String.index_opt size_line ';' with
          | Some i -> String.sub size_line 0 i
          | None -> size_line
        in
        match int_of_string_opt ("0x" ^ String.trim hex) with
        | None -> failwith "bad chunk size"
        | Some 0 ->
            let rec trailers () = if line reader <> "" then trailers () in
            trailers ()
        | Some n ->
            Buffer.add_string b (take n reader);
            ignore (line reader);
            chunks ()
      in
      chunks ();
      Buffer.contents b)
    else
      match Option.bind (find "content-length") int_of_string_opt with
      | Some n -> take n reader
      | None ->
          to_end := true;
          take_all reader
  in
  let close =
    match lower "connection" with Some v -> v = "close" | None -> version = "HTTP/1.0"
  in
  { status; headers; body; keep = (not close) && not !to_end }

type pool = { env : env; endpoint : endpoint; mutable idle : conn list; mutable shut : bool }

let pool env endpoint = { env; endpoint; idle = []; shut = false }

let shutdown p =
  p.shut <- true;
  List.iter close_conn p.idle;
  p.idle <- []

let take p =
  match p.idle with
  | c :: rest ->
      p.idle <- rest;
      c.reused <- true;
      c
  | [] -> connect p.env p.endpoint

let give_back p c keep =
  if keep && (not p.shut) && List.length p.idle < 8 then p.idle <- c :: p.idle else close_conn c

(* One exchange. A kept connection the server has since closed fails before any answer
   arrives; that one case is tried again on a fresh connection, at no cost to the caller. *)
let rec exchange p ~meth ~target ~headers ~body =
  let c = take p in
  let request =
    let b = Buffer.create 512 in
    Printf.bprintf b "%s %s HTTP/1.1\r\nHost: %s\r\n" meth target (host_header p.endpoint);
    List.iter (fun (k, v) -> Printf.bprintf b "%s: %s\r\n" k v) headers;
    (match body with
    | Some body ->
        Printf.bprintf b "Content-Type: application/json\r\nContent-Length: %d\r\n\r\n%s"
          (String.length body) body
    | None -> Buffer.add_string b (if meth = "GET" then "\r\n" else "Content-Length: 0\r\n\r\n"));
    Buffer.contents b
  in
  let answered = ref false in
  match
    Eio.Flow.copy_string request c.flow;
    (* Peeking forces the first byte: past this point the server has begun to answer. *)
    ignore (Eio.Buf_read.peek_char c.reader |> function None -> raise End_of_file | Some ch -> ch);
    answered := true;
    read_response c.reader ~head:(meth = "HEAD")
  with
  | response ->
      give_back p c response.keep;
      response
  | exception (Eio.Cancel.Cancelled _ as ex) ->
      close_conn c;
      raise ex
  | exception ex ->
      close_conn c;
      if c.reused && not !answered then exchange p ~meth ~target ~headers ~body else raise ex

let describe = function
  | Failure m -> m
  | End_of_file -> "the connection was closed"
  | ex -> Printexc.to_string ex

let member name = function
  | `Assoc fields -> ( match List.assoc_opt name fields with Some v -> v | None -> `Null)
  | _ -> `Null

let string_member name j = match member name j with `String s -> Some s | _ -> None

(* Full jitter from 250 ms, so retries from many clients spread out instead of arriving together. *)
let backoff attempt = Random.float (Float.min (250. *. (2. ** float_of_int attempt)) 8000.) /. 1000.

type request = {
  meth : string;
  path : string;
  query : (string * string) list;
  body : Yojson.Safe.t option;
  key : string option;  (** The idempotency key. *)
}

let request ?(query = []) ?body ?key meth path = { meth; path; query; body; key }

(* A call with the contract's retries: only rate_limited, internal, upstream_failed and
   network failures, with backoff, and the server's Retry-After when it gives one. *)
let call p ~token ~max_retries ~timeout (r : request) : (Yojson.Safe.t, Error.t) result =
  let target = p.endpoint.prefix ^ r.path ^ query_string r.query in
  let headers =
    [
      ("Authorization", "Bearer " ^ token);
      ("Accept", "application/json");
      ("User-Agent", "orderfill-ocaml/1.0.0");
    ]
    @ match r.key with Some key -> [ ("Idempotency-Key", key) ] | None -> []
  in
  let body = Option.map Yojson.Safe.to_string r.body in
  let rec attempt n wait last =
    if n > max_retries then Error last
    else (
      if n > 0 then p.env.sleep (match wait with Some w -> w | None -> backoff n);
      if p.shut then Error (Error.closed ())
      else
        match p.env.timeout timeout (fun () -> exchange p ~meth:r.meth ~target ~headers ~body) with
        | exception (Eio.Cancel.Cancelled _ as ex) -> raise ex
        | exception ex ->
            attempt (n + 1) None (Error.network ("could not reach OrderFill: " ^ describe ex))
        | None ->
            attempt (n + 1) None (Error.network "could not reach OrderFill: no answer in time")
        | Some response when response.status >= 200 && response.status < 300 -> (
            if String.trim response.body = "" then Ok `Null
            else
              match Yojson.Safe.from_string response.body with
              | json -> Ok json
              | exception _ -> Error (Error.network "unreadable response"))
        | Some response ->
            let payload = try Yojson.Safe.from_string response.body with _ -> `Null in
            let error =
              Error.make ~status:response.status
                ?details:(match member "details" payload with `Null -> None | d -> Some d)
                ?request_id:
                  (match string_member "requestId" payload with
                  | Some id -> Some id
                  | None -> header response "x-request-id")
                (Error.code_of_string
                   (Option.value (string_member "error" payload) ~default:"internal"))
                (Option.value (string_member "message" payload)
                   ~default:(Printf.sprintf "HTTP %d" response.status))
            in
            if Error.retryable error then
              attempt (n + 1)
                (Option.bind (header response "retry-after") float_of_string_opt)
                error
            else Error error)
  in
  attempt 0 None (Error.network "no response")
