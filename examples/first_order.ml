(* Connect an account, check an order, place it, read it back.

       ORDERFILL_API_KEY=of_live_… MT5_LOGIN=… MT5_PASSWORD=… MT5_SERVER=Exness-MT5Trial9 \
           dune exec examples/first_order.exe *)

open Orderfill

let env name = match Sys.getenv_opt name with Some v -> v | None -> failwith ("set " ^ name)

let () =
  Eio_main.run @@ fun eio ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env:eio ~token:(env "ORDERFILL_API_KEY") () in
  (* Adds the account and waits until it can trade (20-40 seconds on a cold start). *)
  let connected =
    ok_exn
      (Client.connect client ~login:(env "MT5_LOGIN") ~password:(env "MT5_PASSWORD")
         ~server:(env "MT5_SERVER") ())
  in
  (* Saved, but it cannot connect yet: tell your user. *)
  Option.iter print_endline (Connected.notice connected);
  let gold = Connected.handle connected in

  let check = ok_exn (Account.check_order gold ~symbol:"XAUUSD" ~side:Buy ~volume:0.01 ()) in
  Printf.printf "margin needed: %s (%s)\n"
    (match check.margin with Some m -> string_of_float m | None -> "unknown")
    check.message;

  let result = ok_exn (Account.place_order gold ~symbol:"XAUUSD" ~side:Buy ~volume:0.01 ()) in
  if not result.ok then Printf.printf "the broker declined: %s\n" result.message;

  List.iter
    (fun (p : Types.position) ->
      (* [symbol] is what you sent; [broker_symbol] is what your broker calls it. *)
      Printf.printf "%s %s %s %.2f\n" p.ticket p.symbol p.broker_symbol p.profit)
    (ok_exn (Account.positions gold));
  Client.close client
