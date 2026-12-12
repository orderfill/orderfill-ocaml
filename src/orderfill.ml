(** OrderFill: trade your own MetaTrader account from anywhere, by canonical symbol name.

    {[
    let () =
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let client = Orderfill.Client.create ~sw ~env ~token:(Sys.getenv "ORDERFILL_API_KEY") () in
      let account =
        Orderfill.ok_exn (Orderfill.Client.connect client ~login ~password ~server ())
      in
      let me = Orderfill.Connected.handle account in
      let order =
        Orderfill.ok_exn
          (Orderfill.Account.place_order me ~symbol:"XAUUSD" ~side:Buy ~volume:0.1 ())
      in
      print_endline order.message;
      Orderfill.Client.close client
    ]}

    Every call returns a [result]; {!ok_exn} turns one into a value or an exception. *)

module Error = Error
module Types = Types
module Client = Client
module Account = Account
module Connected = Connected
module Feed = Feed
module Stream = Stream

let version = "1.0.0"

(** The value of an [Ok], or raise {!Error.Orderfill_error}. Handy in scripts. *)
let ok_exn = function Ok value -> value | Error error -> raise (Error.Orderfill_error error)
