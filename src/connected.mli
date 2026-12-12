(** One trading account, connected: what {!Client.connect} returns.

    It has every {!module-Account} call through {!handle}, plus live feeds and the account's state.
    The feeds share the client's one socket, which reconnects and subscribes again by itself. *)

open Types

type t

val handle : t -> Account.t
(** The account, for every call in {!module-Account}. Its trading calls go over the open socket when
    there is one, and over REST when there is not. *)

val id : t -> string

val account : t -> account
(** The account as stored: login, server, label, status. *)

val notice : t -> string option
(** Set when the account was saved but cannot connect yet. Show it to whoever is waiting. *)

val created : t -> bool
(** False when this login was already added, and this is the same account again. *)

(** {1 State} *)

type state =
  | Connecting
  | Ready
  | Degraded  (** OrderFill is reconnecting the account to its broker. *)
  | Reconnecting  (** This program's own connection to OrderFill is down. *)
  | Stale  (** A tick feed went silent while the account was ready; it was subscribed again. *)
  | Failed

val state : t -> state
val state_to_string : state -> string

val on_state : t -> (state -> unit) -> unit
(** Hear every change of state. *)

(** {1 Live feeds} *)

val ticks : t -> ?latest:bool -> ?interval_ms:int -> string -> (quote Feed.t, Error.t) result
(** Live prices for one symbol, canonical or the broker's own name.

    By default the feed keeps only the newest unread tick, so a slow reader never trades on an old
    price. [~latest:false] keeps every tick, up to 1,000. [interval_ms] asks for at most one update
    per that many milliseconds. *)

(** What {!val-stream} can follow, and what each carries. *)
type _ stream =
  | Positions : position list stream  (** The whole open set on every change. *)
  | Orders : order list stream  (** The whole pending set on every change. *)
  | Executions : execution stream
      (** New fills. After a reconnect, the fills missed while it was down come first. *)
  | Account : account_snapshot stream  (** Balance, equity and margin. *)

val stream : t -> 'a stream -> ('a Feed.t, Error.t) result
(** {[
    let fills = Orderfill.ok_exn (Connected.stream account Executions) in
    Feed.on fills (fun fill -> Printf.printf "%s %f\n%!" fill.symbol fill.price)
    ]} *)

val close : t -> unit
(** Stop this account's feeds. The account stays connected on OrderFill's side. *)

(**/**)

val make : Core.t -> connect_result -> t
val core : t -> Core.account_core
val set_account : t -> account -> unit
