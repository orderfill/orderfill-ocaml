(* List what an account can trade: the name you write, and what the broker calls it.

       ORDERFILL_API_KEY=of_live_… ACCOUNT_ID=… dune exec examples/every_symbol.exe *)

open Orderfill

let env name = match Sys.getenv_opt name with Some v -> v | None -> failwith ("set " ^ name)

let () =
  Eio_main.run @@ fun eio ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.create ~sw ~env:eio ~token:(env "ORDERFILL_API_KEY") () in
  let account = Client.account client (env "ACCOUNT_ID") in
  let listing = ok_exn (Account.symbols account ~all:true ()) in
  if listing.affix <> "" then Printf.printf "this broker adds %S to its names\n" listing.affix;
  List.iter
    (fun (s : Types.resolved_symbol) ->
      Printf.printf "%-12s %-16s %s\n"
        (Option.value s.canonical ~default:"-")
        s.broker_symbol
        (if s.tradable then "" else "(not tradable now)"))
    listing.symbols;
  Client.close client
