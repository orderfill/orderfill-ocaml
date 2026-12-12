(* What the contract promises, checked against a stand-in server (see standin.ml). *)

open Orderfill
open Orderfill.Types
module Ws = Orderfill__Websocket
module Http = Orderfill__Http

type json = Yojson.Safe.t

let id = "7d0c1b2a-0000-4000-8000-000000000000"
let token = "of_live_testprefix_testsecret"
let member = Standin.member
let str name j = match member name j with `String s -> s | _ -> ""

exception Done

(* One test: a fresh stand-in server, torn down with everything else when the test ends. *)
let run f () =
  Eio_main.run @@ fun env ->
  try
    Eio.Switch.run @@ fun sw ->
    (match
       Eio.Time.with_timeout env#clock 30. (fun () ->
           Ok (f ~sw ~env (Standin.start ~sw ~net:env#net)))
     with
    | Ok () -> ()
    | Error `Timeout -> Alcotest.fail "the test hung");
    raise Done
  with Done -> ()

let fast : Stream.options =
  { idle_timeout = 60.; call_timeout = 2.; backoff_base = 0.01; backoff_cap = 0.05 }

let client ?transport ?stale_after ?(stream_options = fast) ?(max_retries = 2) ~sw ~env
    (w : Standin.t) =
  Client.create ~sw ~env ~token ~base_url:(Standin.base w) ~max_retries ?transport ?stale_after
    ~stream_options ()

let ok = function Ok v -> v | Error e -> Alcotest.failf "unexpected error: %s" (Error.to_string e)
let err = function Ok _ -> Alcotest.fail "expected an error" | Error (e : Error.t) -> e
let code (e : Error.t) = Error.code_to_string e.code

let eventually env what pred =
  let rec go n =
    if pred () then ()
    else if n = 0 then Alcotest.failf "never happened: %s" what
    else (
      Eio.Time.sleep env#clock 0.01;
      go (n - 1))
  in
  go 500

let path (r : Standin.request) = List.hd (String.split_on_char '?' r.target)
let key (r : Standin.request) = Option.value (Standin.header r "idempotency-key") ~default:""
let check_s = Alcotest.(check string)
let check_i = Alcotest.(check int)
let check_b = Alcotest.(check bool)

let account_json ?label () : json =
  `Assoc
    [
      ("id", `String id);
      ("platform", `String "mt5");
      ("login", `String "10001");
      ("server", `String "Example-Demo");
      ("transport", `String "auto");
      ("label", match label with Some l -> `String l | None -> `Null);
      ("status", `String "active");
      ("chartSymbol", `Null);
    ]

let result_json : json =
  `Assoc
    [
      ( "result",
        `Assoc
          [
            ("ok", `Bool true);
            ("ticket", `String "77");
            ("price", `Float 1.1);
            ("message", `String "done");
          ] );
    ]

let health_json connected : json =
  `Assoc
    [
      ( "health",
        `Assoc
          [
            ("connected", `Bool connected);
            ("tradeAllowed", `Bool connected);
            ("pingMs", `Null);
            ("build", `Int 5000);
          ] );
    ]

let quote_json bid : json =
  `Assoc
    [
      ("symbol", `String "XAUUSD");
      ("brokerSymbol", `String "XAUUSDm");
      ("bid", `Float bid);
      ("ask", `Float (bid +. 0.1));
      ("time", `Int 1);
    ]

let execution_json eid at : json =
  `Assoc
    [
      ("id", `String eid);
      ("ticket", `String "1");
      ("symbol", `String "EURUSD");
      ("brokerSymbol", `String "EURUSD");
      ("side", `String "buy");
      ("volume", `Float 0.1);
      ("price", `Float 1.1);
      ("profit", `Float 0.);
      ("commission", `Float 0.);
      ("swap", `Float 0.);
      ("fee", `Float 0.);
      ("entry", `String "in");
      ("orderTicket", `String "9");
      ("at", `Int at);
    ]

(* A stand-in that behaves like a healthy OrderFill for one account. *)
let healthy ?(health = fun () -> Standin.ok (health_json true)) (w : Standin.t) =
  let created = ref false in
  w.handler <-
    (fun r ->
      match (r.meth, path r) with
      | "POST", "/v1/accounts" ->
          let first = not !created in
          created := true;
          Reply
            ( (if first then 201 else 200),
              [],
              `Assoc [ ("account", account_json ()); ("notice", `Null); ("created", `Bool first) ]
            )
      | "GET", p when p = "/v1/accounts/" ^ id ^ "/health" -> health ()
      | "GET", p when p = "/v1/accounts/" ^ id ->
          Standin.ok (`Assoc [ ("account", account_json ~label:"JOHN DOE" ()) ])
      | "POST", p when p = "/v1/accounts/" ^ id ^ "/orders" -> Standin.ok result_json
      | _ -> Standin.error 404 "not_found" "nothing here")

let connect ?wait ?timeout c =
  Client.connect c ?wait ?timeout ~poll_interval:0.02 ~login:"10001" ~password:"pw"
    ~server:"Example-Demo" ()

let place a = Account.place_order a ~symbol:"EURUSD" ~side:Buy ~volume:0.01 ()

(* ── REST ─────────────────────────────────────────────────────────────────── *)

let sends_key_and_bearer ~sw ~env (w : Standin.t) =
  w.handler <- (fun _ -> Standin.ok result_json);
  let a = Client.account (client ~sw ~env w) id in
  let result = ok (place a) in
  check_b "ok" true result.ok;
  check_s "ticket" "77" (Option.get result.ticket);
  ignore
    (ok
       (Account.place_order a ~key:"mine-1" ~symbol:"EURUSD" ~side:Sell ~volume:0.02
          ~stop_loss_pips:20. ()));
  match Standin.requests w with
  | [ first; second ] ->
      check_s "bearer" ("Bearer " ^ token) (Option.get (Standin.header first "authorization"));
      check_i "a generated key is a UUID" 36 (String.length (key first));
      check_b "version 4" true ((key first).[14] = '4');
      check_s "the caller's key is kept" "mine-1" (key second);
      check_s "body"
        {|{"symbol":"EURUSD","side":"sell","volume":0.02,"kind":"market","stopLossPips":20.0}|}
        (Yojson.Safe.to_string second.body)
  | _ -> Alcotest.fail "expected two requests"

let retries_with_the_same_key ~sw ~env (w : Standin.t) =
  let calls = ref 0 in
  w.handler <-
    (fun _ ->
      incr calls;
      if !calls = 1 then Standin.error 502 "upstream_failed" "the broker did not answer"
      else Standin.ok result_json);
  ignore (ok (place (Client.account (client ~sw ~env w) id)));
  match Standin.requests w with
  | [ first; second ] -> check_s "same key on the retry" (key first) (key second)
  | _ -> Alcotest.fail "expected exactly one retry"

let gives_up_after_three ~sw ~env (w : Standin.t) =
  w.handler <- (fun _ -> Standin.error 500 "internal" "broken");
  let e = err (Account.positions (Client.account (client ~sw ~env w) id)) in
  check_s "code" "internal" (code e);
  check_i "three attempts" 3 (List.length (Standin.requests w))

let final_errors_are_not_retried ~sw ~env (w : Standin.t) =
  let answers =
    ref
      [
        (501, "not_supported");
        (409, "login_failed");
        (409, "server_unknown");
        (409, "plan_limit");
        (400, "bad_request");
      ]
  in
  w.handler <-
    (fun _ ->
      match !answers with
      | (status, c) :: rest ->
          answers := rest;
          Standin.error status c "no"
      | [] -> Standin.ok `Null);
  let a = Client.account (client ~sw ~env w) id in
  List.iter
    (fun expected -> check_s "code" expected (code (err (Account.positions a))))
    [ "not_supported"; "login_failed"; "server_unknown"; "plan_limit"; "bad_request" ];
  check_i "one request each" 5 (List.length (Standin.requests w))

let error_carries_everything ~sw ~env (w : Standin.t) =
  w.handler <-
    (fun _ ->
      Reply
        ( 400,
          [],
          `Assoc
            [
              ("error", `String "bad_request");
              ("message", `String "volume is too small");
              ("details", `Assoc [ ("hint", `String "The smallest is 0.01.") ]);
              ("requestId", `String "req_1");
            ] ));
  let e = err (place (Client.account (client ~sw ~env w) id)) in
  check_s "code" "bad_request" (code e);
  check_i "status" 400 e.status;
  check_s "message" "volume is too small" e.message;
  check_s "hint" "The smallest is 0.01." (Option.get (Error.hint e));
  check_s "request id" "req_1" (Option.get e.request_id);
  check_s "printed" "bad_request: volume is too small (The smallest is 0.01.)" (Error.to_string e);
  (* The header is used when the body has no id; an unknown code is kept as it is. *)
  w.handler <-
    (fun _ ->
      Reply
        ( 418,
          [ ("X-Request-Id", "req_2") ],
          `Assoc [ ("error", `String "teapot"); ("message", `String "no") ] ));
  let e = err (Account.positions (Client.account (client ~sw ~env w) id)) in
  check_s "unknown code" "teapot" (code e);
  check_s "request id from the header" "req_2" (Option.get e.request_id)

let honours_retry_after ~sw ~env (w : Standin.t) =
  let calls = ref 0 in
  w.handler <-
    (fun _ ->
      incr calls;
      if !calls = 1 then
        Standin.error ~headers:[ ("Retry-After", "0.3") ] 429 "rate_limited" "slow down"
      else Standin.ok (`Assoc [ ("positions", `List []) ]));
  let started = Eio.Time.now env#clock in
  ignore (ok (Account.positions (Client.account (client ~sw ~env w) id)));
  check_b "waited as long as the server asked" true (Eio.Time.now env#clock -. started >= 0.29)

let dropped_connection_is_retried ~sw ~env (w : Standin.t) =
  let calls = ref 0 in
  w.handler <-
    (fun _ ->
      incr calls;
      if !calls = 1 then Drop else Standin.ok (`Assoc [ ("positions", `List []) ]));
  ignore (ok (Account.positions (Client.account (client ~sw ~env w) id)));
  check_i "second attempt answered" 2 !calls;
  w.handler <- (fun _ -> Drop);
  let e = err (Account.positions (Client.account (client ~sw ~env w ~max_retries:1) id)) in
  check_s "a network error when it never answers" "network" (code e);
  check_i "no status" 0 e.status

let unreachable_is_a_network_error ~sw ~env (_ : Standin.t) =
  let c = Client.create ~sw ~env ~token ~base_url:"http://127.0.0.1:9/v1" ~max_retries:0 () in
  check_s "code" "network" (code (err (Client.accounts c)))

let keeps_one_connection ~sw ~env (w : Standin.t) =
  w.handler <- (fun _ -> Standin.ok (`Assoc [ ("positions", `List []) ]));
  let a = Client.account (client ~sw ~env w) id in
  for _ = 1 to 5 do
    ignore (ok (Account.positions a))
  done;
  check_i "five calls, one connection" 1 w.connections;
  (* A kept connection the server has closed is replaced without the caller noticing. *)
  w.handler <- (fun _ -> Reply_then_close (200, `Assoc [ ("positions", `List []) ]));
  ignore (ok (Account.positions a));
  w.handler <- (fun _ -> Standin.ok (`Assoc [ ("positions", `List []) ]));
  ignore (ok (Account.positions a));
  check_i "a second connection, and no error" 2 w.connections;
  check_i "no retry was spent" 7 (List.length (Standin.requests w))

let reads_chunked_bodies ~sw ~env (w : Standin.t) =
  w.handler <-
    (fun _ ->
      Raw
        "HTTP/1.1 200 OK\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         10\r\n\
         {\"positions\":[],\r\n\
         8;x=y\r\n\
         \"more\":1\r\n\
         1\r\n\
         }\r\n\
         0\r\n\
         Trailer: x\r\n\
         \r\n");
  let a = Client.account (client ~sw ~env w) id in
  check_i "decoded" 0 (List.length (ok (Account.positions a)));
  check_i "and the connection is still usable" 0 (List.length (ok (Account.positions a)));
  check_i "one connection" 1 w.connections

let builds_the_right_requests ~sw ~env (w : Standin.t) =
  w.handler <-
    (fun _ ->
      Standin.ok
        (`Assoc
           [
             ("result", `Assoc [ ("ok", `Bool true); ("message", `String "") ]);
             ("health", member "health" (health_json true));
             ("quote", quote_json 1.);
             ("webhook", `Null);
           ]));
  let a = Client.account (client ~sw ~env w) id in
  ignore (ok (Account.health ~wake:false a));
  ignore (ok (Account.quote a "Volatility 75 Index"));
  ignore (ok (Account.close_position a ~volume:0.05 "123"));
  ignore (ok (Account.close_position a ~percent:50. "123"));
  ignore (ok (Account.modify_position a ~take_profit:2500. "123"));
  ignore (ok (Account.modify_order a ~price:1.075 ~stop_loss_percent:1.5 "9"));
  ignore (Account.set_webhook_settings a ~default_volume:None ~close_opposite:false ());
  ignore (ok (Account.cancel_order a "9"));
  let seen =
    List.map
      (fun (r : Standin.request) -> (r.meth, r.target, Yojson.Safe.to_string r.body))
      (Standin.requests w)
  in
  let base = "/v1/accounts/" ^ id in
  Alcotest.(check (list (triple string string string)))
    "requests"
    [
      ("GET", base ^ "/health?wake=false", "null");
      ("GET", base ^ "/quotes/Volatility%2075%20Index", "null");
      ("DELETE", base ^ "/positions/123?volume=0.05", "null");
      ("DELETE", base ^ "/positions/123?percent=50", "null");
      ("PATCH", base ^ "/positions/123", {|{"takeProfit":2500.0}|});
      ("PATCH", base ^ "/orders/9", {|{"price":1.075,"stopLossPercent":1.5}|});
      ("PATCH", base ^ "/webhook", {|{"defaultVolume":null,"closeOpposite":false}|});
      ("DELETE", base ^ "/orders/9", "null");
    ]
    seen;
  check_b "every trading call carried a key" true
    (List.for_all
       (fun (r : Standin.request) ->
         r.meth = "GET" || String.ends_with ~suffix:"/webhook" (path r) || key r <> "")
       (Standin.requests w))

let tolerates_old_and_new_servers ~sw ~env (w : Standin.t) =
  (* An older server: none of the later fields. A newer one: fields this version has never seen. *)
  w.handler <-
    (fun r ->
      if r.meth = "POST" then
        Standin.ok
          (`Assoc
             [
               ( "result",
                 `Assoc
                   [
                     ("ok", `Bool false);
                     ("ticket", `Null);
                     ("price", `Null);
                     ("message", `String "Market closed");
                   ] );
             ])
      else
        Standin.ok
          (`Assoc
             [
               ("capabilities", `Assoc [ ("quotes", `Bool true); ("teleport", `Bool true) ]);
               ("fromTheFuture", `Int 1);
             ]));
  let a = Client.account (client ~sw ~env w) id in
  let declined = ok (place a) in
  check_b "a decline is an answer, not an error" false declined.ok;
  check_s "the broker's reason" "Market closed" declined.message;
  check_b "no timings on an old server" true (declined.timings = None);
  let caps = ok (Account.capabilities a) in
  check_b "known capability" true caps.quotes;
  check_b "a missing capability reads as false" false caps.candles

let closed_client_refuses ~sw ~env (w : Standin.t) =
  let c = client ~sw ~env w in
  Client.close c;
  check_s "code" "closed" (code (err (Client.accounts c)));
  check_i "nothing was sent" 0 (List.length (Standin.requests w))

(* ── connect ──────────────────────────────────────────────────────────────── *)

let connect_waits_until_ready ~sw ~env (w : Standin.t) =
  let polls = ref 0 in
  healthy w ~health:(fun () ->
      incr polls;
      Standin.ok (health_json (!polls >= 3)));
  let c = client ~sw ~env w in
  let account = ok (connect c) in
  check_b "asked until it was connected" true (!polls >= 3);
  check_b "created" true (Connected.created account);
  check_s "the label the login filled in" "JOHN DOE" (Option.get (Connected.account account).label);
  check_s "state" "ready" (Connected.state_to_string (Connected.state account));
  let again = ok (connect c) in
  check_b "the same login again is the same account" false (Connected.created again);
  check_s "same id" id (Connected.id again)

let connect_fails_at_once ~sw ~env (w : Standin.t) =
  let polls = ref 0 in
  let answer = ref (Standin.error 409 "login_failed" "The broker refused the login.") in
  healthy w ~health:(fun () ->
      incr polls;
      !answer);
  let c = client ~sw ~env w in
  check_s "login_failed" "login_failed" (code (err (connect c)));
  check_i "asked once" 1 !polls;
  answer :=
    Reply
      ( 409,
        [],
        `Assoc
          [
            ("error", `String "server_unknown");
            ("message", `String "No such server.");
            ("details", `Assoc [ ("reason", `String "not_found") ]);
          ] );
  check_s "a server that was not found" "server_unknown" (code (err (connect c)));
  check_i "asked once more" 2 !polls;
  answer :=
    Reply
      ( 400,
        [],
        `Assoc
          [
            ("error", `String "bad_request");
            ("message", `String "This is an MT4 server.");
            ("details", `Assoc [ ("reason", `String "wrong_platform") ]);
          ] );
  check_s "wrong platform" "bad_request" (code (err (connect c)));
  check_i "and once more" 3 !polls

let connect_keeps_waiting_while_searching ~sw ~env (w : Standin.t) =
  let polls = ref 0 in
  healthy w ~health:(fun () ->
      incr polls;
      if !polls < 3 then
        Reply
          ( 409,
            [],
            `Assoc
              [
                ("error", `String "server_unknown");
                ("message", `String "Looking for the server.");
                ("details", `Assoc [ ("searching", `Bool true) ]);
              ] )
      else Standin.ok (health_json true));
  ignore (ok (connect (client ~sw ~env w)));
  check_i "waited through the search" 3 !polls

let connect_times_out_with_a_hint ~sw ~env (w : Standin.t) =
  healthy w ~health:(fun () -> Standin.error 409 "conflict" "The account is logging in.");
  let e = err (connect ~timeout:0.15 (client ~sw ~env w)) in
  check_s "code" "timeout" (code e);
  check_s "the hint repeats the last thing said" "The account is logging in."
    (Option.get (Error.hint e));
  check_b "names the account" true (e.message = "10001 on Example-Demo did not connect within 0 s")

let connect_without_waiting ~sw ~env (w : Standin.t) =
  healthy w ~health:(fun () -> Alcotest.fail "health must not be asked");
  let account = ok (connect ~wait:false (client ~sw ~env w)) in
  check_s "state" "connecting" (Connected.state_to_string (Connected.state account))

(* ── the socket ───────────────────────────────────────────────────────────── *)

let ready env (w : Standin.t) =
  eventually env "the socket is authenticated" (fun () -> List.mem "auth" (Standin.methods_seen w))

let order_frames (w : Standin.t) =
  List.filter (fun f -> member "method" f = `String "orders.place") (Standin.frames w)

(* Answer orders over the socket the way the server does. *)
let answer_orders (w : Standin.t) =
  w.on_frame <-
    (fun t socket frame ->
      if member "method" frame = `String "orders.place" then
        socket.send
          (`Assoc [ ("jsonrpc", `String "2.0"); ("id", member "id" frame); ("result", result_json) ])
      else Standin.default_frame t socket frame)

let auth_goes_first_and_never_in_the_url ~sw ~env (w : Standin.t) =
  healthy w;
  ignore (ok (connect (client ~sw ~env w)));
  ready env w;
  let first = List.hd (Standin.frames w) in
  check_s "the first frame is auth" "auth" (str "method" first);
  check_s "with the key" token (str "token" (member "params" first));
  check_s "the URL carries no key" "/v1/ws" (List.hd w.socket_targets)

let orders_use_the_open_socket ~sw ~env (w : Standin.t) =
  healthy w;
  answer_orders w;
  let c = client ~sw ~env w in
  let account = ok (connect c) in
  ready env w;
  eventually env "socket ready" (fun () -> Connected.state account = Ready);
  Eio.Time.sleep env#clock 0.05;
  let before = List.length (Standin.requests w) in
  let result =
    ok
      (Account.place_order (Connected.handle account) ~key:"k-1" ~symbol:"EURUSD" ~side:Buy
         ~volume:0.01 ())
  in
  check_s "ticket" "77" (Option.get result.ticket);
  check_i "nothing went over REST" before (List.length (Standin.requests w));
  (match order_frames w with
  | [ frame ] ->
      let p = member "params" frame in
      check_s "account" id (str "accountId" p);
      check_s "key" "k-1" (str "idempotencyKey" p);
      check_s "symbol" "EURUSD" (str "symbol" p)
  | _ -> Alcotest.fail "expected one order over the socket");
  (* client.account(id) stays on REST, as the contract says. *)
  ignore (ok (place (Client.account c id)));
  check_i "REST for a plain handle" (before + 1) (List.length (Standin.requests w));
  check_i "still one socket order" 1 (List.length (order_frames w))

let rest_transport_opens_no_socket ~sw ~env (w : Standin.t) =
  healthy w;
  let account = ok (connect (client ~sw ~env w ~transport:Rest)) in
  ignore (ok (place (Connected.handle account)));
  Eio.Time.sleep env#clock 0.05;
  check_i "no socket" 0 w.socket_count;
  check_b "the order went over REST" true
    (List.exists (fun r -> path r = "/v1/accounts/" ^ id ^ "/orders") (Standin.requests w))

let socket_dying_mid_order_falls_back ~sw ~env (w : Standin.t) =
  healthy w;
  w.on_frame <-
    (fun t socket frame ->
      if member "method" frame = `String "orders.place" then socket.drop ()
      else Standin.default_frame t socket frame);
  let account = ok (connect (client ~sw ~env w)) in
  ready env w;
  Eio.Time.sleep env#clock 0.05;
  let result = ok (place (Connected.handle account)) in
  check_s "the order still went through" "77" (Option.get result.ticket);
  let sent = str "idempotencyKey" (member "params" (List.hd (order_frames w))) in
  let rest = List.find (fun r -> path r = "/v1/accounts/" ^ id ^ "/orders") (Standin.requests w) in
  check_s "REST carried the same key" sent (key rest)

let tick_key = id ^ ":ticks:XAUUSD"

let push_tick w bid =
  Standin.stream_data w ~subscription:tick_key ~stream:"ticks" [ quote_json bid ]

let subscribes (w : Standin.t) =
  List.length (List.filter (( = ) "subscribe") (Standin.methods_seen w))

let feeds_deliver ~sw ~env (w : Standin.t) =
  healthy w;
  let account = ok (connect (client ~sw ~env w)) in
  let ticks = ok (Connected.ticks account "XAUUSD") in
  let subscribe = List.find (fun f -> member "method" f = `String "subscribe") (Standin.frames w) in
  check_s "what was asked for"
    (Printf.sprintf {|{"accountId":"%s","stream":"ticks","params":{"symbol":"XAUUSD"}}|} id)
    (Yojson.Safe.to_string (member "params" subscribe));
  push_tick w 1.;
  push_tick w 2.;
  push_tick w 3.;
  Eio.Time.sleep env#clock 0.05;
  check_b "only the newest tick is kept" true ((Option.get (Feed.next ticks)).bid = 3.);
  let every = ok (Connected.ticks account ~latest:false "XAUUSD") in
  check_i "one subscription shared" 1 (subscribes w);
  push_tick w 4.;
  push_tick w 5.;
  Eio.Time.sleep env#clock 0.05;
  check_b "every tick kept, in order" true
    ((Option.get (Feed.next every)).bid = 4. && (Option.get (Feed.next every)).bid = 5.);
  (* Positions arrive as the whole open set per update. *)
  let positions = ok (Connected.stream account Positions) in
  Standin.stream_data w ~subscription:(id ^ ":positions") ~stream:"positions" [];
  check_i "an empty set is an update too" 0 (List.length (Option.get (Feed.next positions)));
  Feed.stop every;
  check_b "a stopped feed ends" true (Feed.next every = None);
  Eio.Time.sleep env#clock 0.05;
  check_b "the shared subscription stays while a feed uses it" false
    (List.mem "unsubscribe" (Standin.methods_seen w));
  Feed.stop ticks;
  eventually env "the last feed off unsubscribes" (fun () ->
      List.mem "unsubscribe" (Standin.methods_seen w))

let reconnects_and_resubscribes ~sw ~env (w : Standin.t) =
  healthy w;
  let account = ok (connect (client ~sw ~env w)) in
  let states = ref [] in
  Connected.on_state account (fun s -> states := Connected.state_to_string s :: !states);
  let ticks = ok (Connected.ticks account "XAUUSD") in
  Standin.drop_sockets w;
  eventually env "a second socket" (fun () -> w.socket_count = 2);
  eventually env "subscribed again" (fun () -> subscribes w = 2);
  eventually env "ready again" (fun () -> Connected.state account = Ready);
  check_b "reported reconnecting, then ready" true (List.rev !states = [ "reconnecting"; "ready" ]);
  push_tick w 9.;
  check_b "the feed carries on" true ((Option.get (Feed.next ticks)).bid = 9.)

let rejected_key_is_not_retried ~sw ~env (w : Standin.t) =
  w.on_frame <-
    (fun _ socket frame ->
      if member "method" frame = `String "auth" then
        socket.send
          (`Assoc
             [
               ("jsonrpc", `String "2.0");
               ("method", `String "connection.rejected");
               ("params", `Assoc [ ("message", `String "This key was revoked.") ]);
             ]));
  let url = Printf.sprintf "ws://127.0.0.1:%d/v1/ws" w.port in
  let e = err (Stream.open_ ~options:fast ~sw ~env ~token ~url ()) in
  check_s "code" "unauthorized" (code e);
  check_s "the server's words" "This key was revoked." e.message;
  Eio.Time.sleep env#clock 0.2;
  check_i "one attempt only" 1 w.socket_count

let silent_socket_is_replaced ~sw ~env (w : Standin.t) =
  healthy w;
  ignore (ok (connect (client ~sw ~env w ~stream_options:{ fast with idle_timeout = 0.15 })));
  eventually env "a silent socket is dropped and a new one opened" (fun () -> w.socket_count >= 2)

let silent_ticks_are_reported_stale ~sw ~env (w : Standin.t) =
  healthy w;
  let account = ok (connect (client ~sw ~env w ~stale_after:0.15)) in
  let ticks = ok (Connected.ticks account "XAUUSD") in
  eventually env "stale" (fun () -> Connected.state account = Stale);
  eventually env "subscribed again" (fun () -> subscribes w >= 2);
  push_tick w 7.;
  check_b "the tick arrives" true ((Option.get (Feed.next ticks)).bid = 7.);
  check_s "and the account is ready again" "ready"
    (Connected.state_to_string (Connected.state account))

let close_stops_reconnecting ~sw ~env (w : Standin.t) =
  healthy w;
  let c = client ~sw ~env w in
  let account = ok (connect c) in
  let ticks = ok (Connected.ticks account "XAUUSD") in
  Standin.drop_sockets w;
  Client.close c;
  Eio.Time.sleep env#clock 0.3;
  check_i "no new socket after close" 1 w.socket_count;
  check_b "feeds have ended" true (Feed.next ticks = None);
  check_s "calls are refused" "closed" (code (err (place (Connected.handle account))))

let stream_end_ends_the_feed ~sw ~env (w : Standin.t) =
  healthy w;
  let account = ok (connect (client ~sw ~env w)) in
  let ticks = ok (Connected.ticks account "XAUUSD") in
  Standin.notify w "stream.end"
    (`Assoc
       [
         ("subscription", `String tick_key);
         ("accountId", `String id);
         ("stream", `String "ticks");
         ("reason", `String "account_deleted");
       ]);
  check_b "ended" true (Feed.next ticks = None)

let listener_errors_do_not_break_the_feed ~sw ~env (w : Standin.t) =
  healthy w;
  let account = ok (connect (client ~sw ~env w)) in
  let ticks = ok (Connected.ticks account ~latest:false "XAUUSD") in
  let errors = ref 0 and seen = ref 0 in
  Feed.on_error ticks (fun _ -> incr errors);
  Feed.on ticks (fun _ ->
      incr seen;
      failwith "a bug in the listener");
  push_tick w 1.;
  push_tick w 2.;
  eventually env "both ticks reached the listener" (fun () -> !seen = 2);
  check_i "both errors were reported" 2 !errors

let missed_fills_are_read_after_a_gap ~sw ~env (w : Standin.t) =
  healthy w;
  let rest = w.handler in
  w.handler <-
    (fun r ->
      if path r = "/v1/accounts/" ^ id ^ "/executions" then
        Standin.ok
          (`Assoc [ ("executions", `List [ execution_json "e1" 1000; execution_json "e2" 2000 ]) ])
      else rest r);
  let account = ok (connect (client ~sw ~env w)) in
  let fills = ok (Connected.stream account Executions) in
  Standin.stream_data w ~subscription:(id ^ ":executions") ~stream:"executions"
    [ execution_json "e1" 1000 ];
  check_s "the pushed fill" "e1" (Option.get (Feed.next fills)).id;
  Standin.drop_sockets w;
  check_s "the fill missed while down, read once" "e2" (Option.get (Feed.next fills)).id;
  let asked =
    List.find (fun r -> path r = "/v1/accounts/" ^ id ^ "/executions") (Standin.requests w)
  in
  check_b "asked from the newest fill seen" true
    (String.ends_with ~suffix:"?from=1000" asked.target)

(* ── pure pieces ──────────────────────────────────────────────────────────── *)

let websocket_frames () =
  let roundtrip ~mask payload =
    match Ws.read (Ws.reader (Eio.Buf_read.of_string (Ws.encode ~mask (Text payload)))) with
    | Text got ->
        check_b
          (Printf.sprintf "%d bytes, mask %b" (String.length payload) mask)
          true (got = payload)
    | _ -> Alcotest.fail "not a text frame"
  in
  List.iter
    (fun n ->
      roundtrip ~mask:true (String.init n (fun i -> Char.chr (i mod 251)));
      roundtrip ~mask:false (String.make n 'x'))
    [ 0; 1; 125; 126; 127; 65535; 65536; 70000 ];
  (* A message in three pieces with a ping in the middle. *)
  let piece ~fin opcode payload =
    let f = Bytes.of_string (Ws.frame ~mask:false opcode payload) in
    if not fin then Bytes.set f 0 (Char.chr (Char.code (Bytes.get f 0) land 0x7f));
    Bytes.to_string f
  in
  let reader =
    Ws.reader
      (Eio.Buf_read.of_string
         (piece ~fin:false 0x1 "one " ^ Ws.encode ~mask:false (Ping "p")
        ^ piece ~fin:false 0x0 "two " ^ piece ~fin:true 0x0 "three"))
  in
  check_b "the ping comes through first" true (Ws.read reader = Ping "p");
  check_b "then the whole message" true (Ws.read reader = Text "one two three");
  check_s "the accept key (RFC 6455's own example)" "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
    (Ws.accept_for "dGhlIHNhbXBsZSBub25jZQ==")

let urls () =
  let e = Http.parse_url "https://api.orderfill.trade/v1" in
  check_b "https" true (e.tls && e.host = "api.orderfill.trade" && e.port = 443 && e.prefix = "/v1");
  let e = Http.parse_url "ws://127.0.0.1:4005/v1/ws/" in
  check_b "ws with a port" true
    ((not e.tls) && e.host = "127.0.0.1" && e.port = 4005 && e.prefix = "/v1/ws");
  check_s "host header keeps a non-default port" "127.0.0.1:4005" (Http.host_header e);
  check_s "encoding" "Volatility%2075%20Index" (Http.encode "Volatility 75 Index");
  Alcotest.check_raises "not a URL" (Invalid_argument "Orderfill: not a URL: api.orderfill.trade")
    (fun () -> ignore (Http.parse_url "api.orderfill.trade"))

let error_codes () =
  List.iter
    (fun c -> check_s c c (Error.code_to_string (Error.code_of_string c)))
    [
      "bad_request";
      "unauthorized";
      "forbidden";
      "not_found";
      "conflict";
      "plan_limit";
      "login_failed";
      "server_unknown";
      "rate_limited";
      "internal";
      "not_supported";
      "upstream_failed";
      "timeout";
      "closed";
      "something_new";
    ];
  let retryable c = Error.retryable (Error.make (Error.code_of_string c) "") in
  check_b "what is retried" true
    (List.for_all retryable [ "rate_limited"; "internal"; "upstream_failed"; "network"; "timeout" ]);
  check_b "what never is" false
    (List.exists retryable
       [
         "bad_request";
         "unauthorized";
         "forbidden";
         "not_found";
         "conflict";
         "plan_limit";
         "login_failed";
         "server_unknown";
         "not_supported";
         "closed";
       ])

(* Every recorded response in spec/fixtures decodes into its type. The fixtures live in the
   OrderFill repository, so outside it this test has nothing to read and passes. *)
let fixtures () =
  let rec up dir =
    let candidate = Filename.concat dir "spec/fixtures" in
    if Sys.file_exists candidate then Some candidate
    else
      let parent = Filename.dirname dir in
      if parent = dir then None else up parent
  in
  match up (Sys.getcwd ()) with
  | None -> ()
  | Some dir ->
      let many f j =
        match j with
        | `List items -> List.iter (fun i -> ignore (f i)) items
        | _ -> Alcotest.fail "expected a list"
      in
      let one f j = ignore (f j) in
      let checks : (string * string * (json -> unit)) list =
        [
          ("accounts", "connect", one connect_result_of_yojson);
          ("accounts", "connectAgain", one connect_result_of_yojson);
          ("accounts", "list", fun j -> many account_of_yojson (member "accounts" j));
          ("accounts", "get", fun j -> one account_of_yojson (member "account" j));
          ("accounts", "capabilities", fun j -> one capabilities_of_yojson (member "capabilities" j));
          ("accounts", "summary", one account_summary_of_yojson);
          ("accounts", "health", fun j -> one health_of_yojson (member "health" j));
          ("brokers", "list", fun j -> many broker_of_yojson (member "brokers" j));
          ("brokers", "resolve", one broker_match_of_yojson);
          ("market-data", "quote", fun j -> one quote_of_yojson (member "quote" j));
          ("market-data", "candles", fun j -> many candle_of_yojson (member "candles" j));
          ("market-data", "candles_latest", fun j -> many candle_of_yojson (member "candles" j));
          ("market-data", "instruments", fun j -> many instrument_of_yojson (member "instruments" j));
          ("symbols", "list", one symbol_list_of_yojson);
          ("symbols", "list_all", one symbol_list_of_yojson);
          ("symbols", "set_map", one symbol_list_of_yojson);
          ("symbols", "resolve", fun j -> one resolved_symbol_of_yojson (member "symbol" j));
          ("team", "get", one team_of_yojson);
          ("trading", "check_order", fun j -> one order_check_of_yojson (member "check" j));
          ("trading", "margin_for", one margin_estimate_of_yojson);
          ("trading", "profit_for", one profit_estimate_of_yojson);
          ("trading", "place_order", fun j -> one order_result_of_yojson (member "result" j));
          ("trading", "positions", fun j -> many position_of_yojson (member "positions" j));
          ("trading", "modify_position", fun j -> one order_result_of_yojson (member "result" j));
          ("trading", "close_position", fun j -> one order_result_of_yojson (member "result" j));
          ( "trading",
            "close_position_percent",
            fun j -> one order_result_of_yojson (member "result" j) );
          ( "trading",
            "place_order_distances",
            fun j -> one order_result_of_yojson (member "result" j) );
          ("trading", "modify_order", fun j -> one order_result_of_yojson (member "result" j));
          ("trading", "orders", fun j -> many order_of_yojson (member "orders" j));
          ("trading", "cancel_order", fun j -> one order_result_of_yojson (member "result" j));
          ("trading", "close_positions", fun j -> one close_summary_of_yojson (member "result" j));
          ("trading", "executions", fun j -> many execution_of_yojson (member "executions" j));
          ("trading", "orderHistory", fun j -> many historical_order_of_yojson (member "orders" j));
        ]
      in
      List.iter
        (fun (file, name, check) ->
          let fixture =
            member name (Yojson.Safe.from_file (Filename.concat dir (file ^ ".json")))
          in
          if fixture = `Null then Alcotest.failf "%s.json has no %s" file name;
          try check (member "response" fixture)
          with Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error (cause, at) ->
            Alcotest.failf "%s.json#%s: %s at %s" file name (Printexc.to_string cause)
              (Yojson.Safe.to_string at))
        checks

(* Some build sandboxes (opam's on macOS) forbid even a local socket. The tests that need the
   stand-in server are skipped there, and say so, instead of failing. *)
let sockets_allowed =
  lazy
    (try
       Eio_main.run @@ fun env ->
       Eio.Switch.run @@ fun sw ->
       ignore
         (Eio.Net.listen ~sw ~backlog:1 (Eio.Stdenv.net env) (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)));
       true
     with Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) -> false)

let () =
  let t name f =
    Alcotest.test_case name `Quick (fun () ->
        if Lazy.force sockets_allowed then run f () else Alcotest.skip ())
  in
  let p name f = Alcotest.test_case name `Quick f in
  Alcotest.run "orderfill"
    [
      ( "rest",
        [
          t "a trading call sends a key and the bearer" sends_key_and_bearer;
          t "a retry reuses the key" retries_with_the_same_key;
          t "three attempts, then the error" gives_up_after_three;
          t "errors that will not change are not retried" final_errors_are_not_retried;
          t "an error carries code, status, hint and request id" error_carries_everything;
          t "Retry-After is obeyed" honours_retry_after;
          t "a dropped connection is retried" dropped_connection_is_retried;
          t "an unreachable server is a network error" unreachable_is_a_network_error;
          t "one connection is kept and reused" keeps_one_connection;
          t "chunked bodies" reads_chunked_bodies;
          t "paths, queries and bodies" builds_the_right_requests;
          t "older and newer servers" tolerates_old_and_new_servers;
          t "a closed client refuses calls" closed_client_refuses;
        ] );
      ( "connect",
        [
          t "waits until the account can trade" connect_waits_until_ready;
          t "fails at once when waiting cannot help" connect_fails_at_once;
          t "keeps waiting while the server is searched for" connect_keeps_waiting_while_searching;
          t "times out with the last thing said" connect_times_out_with_a_hint;
          t "wait:false returns at once" connect_without_waiting;
        ] );
      ( "socket",
        [
          t "the key goes in the first message, never the URL" auth_goes_first_and_never_in_the_url;
          t "orders use the open socket" orders_use_the_open_socket;
          t "transport Rest opens no socket" rest_transport_opens_no_socket;
          t "a socket dying mid-order falls back to REST with the same key"
            socket_dying_mid_order_falls_back;
          t "feeds deliver, newest tick first" feeds_deliver;
          t "reconnects and resubscribes" reconnects_and_resubscribes;
          t "a rejected key is not retried" rejected_key_is_not_retried;
          t "a silent socket is replaced" silent_socket_is_replaced;
          t "silent ticks are reported stale" silent_ticks_are_reported_stale;
          t "close stops reconnecting" close_stops_reconnecting;
          t "stream.end ends the feed" stream_end_ends_the_feed;
          t "a listener that raises does not break the feed" listener_errors_do_not_break_the_feed;
          t "fills missed during a gap are read" missed_fills_are_read_after_a_gap;
        ] );
      ( "pieces",
        [
          p "WebSocket frames" websocket_frames;
          p "URLs" urls;
          p "error codes" error_codes;
          p "every fixture decodes" fixtures;
        ] );
    ]
