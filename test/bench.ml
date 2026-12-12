(* How much time the SDK itself adds to a call, measured against a server on this machine
   that answers at once. What is left is the SDK's own work: building the request, the
   round trip over loopback, and reading the answer.

       dune exec --profile release test/bench.exe *)

open Orderfill

let result : Yojson.Safe.t =
  `Assoc
    [
      ( "result",
        `Assoc
          [
            ("ok", `Bool true);
            ("ticket", `String "123456789");
            ("price", `Float 2412.35);
            ("message", `String "done");
            ("stopLoss", `Float 2400.);
            ("takeProfit", `Float 2430.);
            ( "timings",
              `Assoc
                [
                  ("totalMs", `Float 41.2);
                  ("platformMs", `Float 1.1);
                  ("engineMs", `Float 2.0);
                  ("brokerMs", `Float 38.1);
                ] );
          ] );
    ]

let report name samples =
  let sorted = Array.copy samples in
  Array.sort compare sorted;
  let n = Array.length sorted in
  let at p = sorted.(min (n - 1) (int_of_float (float_of_int n *. p))) *. 1e6 in
  Printf.printf "%-34s median %6.0f µs   99%% under %6.0f µs\n%!" name (at 0.5) (at 0.99)

let time clock n f =
  Array.init n (fun _ ->
      let started = Eio.Time.now clock in
      f ();
      Eio.Time.now clock -. started)

exception Done

let () =
  Eio_main.run @@ fun env ->
  try
    Eio.Switch.run @@ fun sw ->
    let w = Standin.start ~sw ~net:env#net in
    let id = "7d0c1b2a-0000-4000-8000-000000000000" in
    w.handler <-
      (fun r ->
        match r.meth with
        | "POST" when String.ends_with ~suffix:"/accounts" r.target ->
            Standin.ok
              (`Assoc
                 [
                   ( "account",
                     `Assoc
                       [
                         ("id", `String id);
                         ("platform", `String "mt5");
                         ("login", `String "1");
                         ("server", `String "S");
                         ("transport", `String "auto");
                         ("label", `Null);
                         ("status", `String "active");
                         ("chartSymbol", `Null);
                       ] );
                   ("notice", `Null);
                   ("created", `Bool true);
                 ])
        | _ -> Standin.ok result);
    w.on_frame <-
      (fun t socket frame ->
        if Standin.member "method" frame = `String "orders.place" then
          socket.send
            (`Assoc
               [ ("jsonrpc", `String "2.0"); ("id", Standin.member "id" frame); ("result", result) ])
        else Standin.default_frame t socket frame);
    let client = Client.create ~sw ~env ~token:"of_live_bench_key" ~base_url:(Standin.base w) () in
    let connected =
      ok_exn (Client.connect client ~wait:false ~login:"1" ~password:"p" ~server:"S" ())
    in
    while not (List.mem "auth" (Standin.methods_seen w)) do
      Eio.Time.sleep env#clock 0.01
    done;
    Eio.Time.sleep env#clock 0.05;
    let order account () =
      ignore
        (ok_exn
           (Account.place_order account ~symbol:"XAUUSD" ~side:Buy ~volume:0.1 ~stop_loss_pips:50.
              ()))
    in
    let n = 5_000 in
    ignore (time env#clock 500 (order (Connected.handle connected)));
    report "an order over the open socket" (time env#clock n (order (Connected.handle connected)));
    report "an order over REST (kept open)" (time env#clock n (order (Client.account client id)));
    let text = Yojson.Safe.to_string (Standin.member "result" result) in
    let started = Unix.gettimeofday () in
    let rounds = 200_000 in
    for _ = 1 to rounds do
      ignore (Types.order_result_of_yojson (Yojson.Safe.from_string text))
    done;
    Printf.printf "%-34s %.2f µs each\n" "reading an order result"
      ((Unix.gettimeofday () -. started) /. float_of_int rounds *. 1e6);
    Client.close client;
    raise Done
  with Done -> ()
