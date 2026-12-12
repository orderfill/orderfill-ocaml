(* Close every losing position on an account you have already connected.

       ORDERFILL_API_KEY=of_live_… ACCOUNT_ID=… dune exec examples/close_the_losers.exe *)

open Orderfill

let env name = match Sys.getenv_opt name with Some v -> v | None -> failwith ("set " ^ name)

let () =
  Eio_main.run @@ fun eio ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env:eio ~token:(env "ORDERFILL_API_KEY") () in
  let account = Client.account client (env "ACCOUNT_ID") in
  (match Account.close_losing account () with
  | Ok summary ->
      Printf.printf "closed %d of %d\n" summary.closed summary.requested;
      (* Accepted by the broker, not confirmed yet. These are not failures. *)
      List.iter (Printf.printf "still closing: %s\n") summary.pending;
      List.iter
        (fun (f : Types.close_failure) -> Printf.printf "%s: %s\n" f.ticket f.message)
        summary.failures
  | Error error ->
      prerr_endline (Error.to_string error);
      exit 1);
  Client.close client
