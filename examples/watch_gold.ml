(* Follow the price of gold on a connected account.

       ORDERFILL_API_KEY=of_live_… MT5_LOGIN=… MT5_PASSWORD=… MT5_SERVER=… dune exec examples/watch_gold.exe *)

open Orderfill

let env name = match Sys.getenv_opt name with Some v -> v | None -> failwith ("set " ^ name)

let () =
  Eio_main.run @@ fun eio ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env:eio ~token:(env "ORDERFILL_API_KEY") () in
  let account =
    ok_exn
      (Client.connect client ~login:(env "MT5_LOGIN") ~password:(env "MT5_PASSWORD")
         ~server:(env "MT5_SERVER") ())
  in
  Connected.on_state account (fun state ->
      Printf.printf "state: %s\n%!" (Connected.state_to_string state));
  (* The feed keeps only the newest tick you have not read, so a slow loop never falls behind. *)
  let ticks = ok_exn (Connected.ticks account "XAUUSD") in
  let rec loop n =
    match Feed.next ticks with
    | Some tick when n > 0 ->
        Printf.printf "%.2f %.2f\n%!" tick.bid tick.ask;
        loop (n - 1)
    | _ -> ()
  in
  loop 100;
  Client.close client
