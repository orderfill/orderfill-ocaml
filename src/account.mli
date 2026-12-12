(** Everything you do to one trading account.

    Get one from {!Client.account} (by id, nothing fetched) or from {!Connected.handle} (after
    {!Client.connect}). Every call returns [Ok value] or [Error] with an {!Error.t}.

    Symbols are canonical ([XAUUSD]) or the broker's exact name. Never write a suffix yourself:
    OrderFill translates the name against what the account really has. *)

open Types

type t

val id : t -> string

(** {1 The account} *)

val get : t -> (account, Error.t) result

val update :
  t ->
  ?password:string ->
  ?label:string ->
  ?chart_symbol:string ->
  ?transport:transport ->
  unit ->
  (account, Error.t) result
(** Change the stored password, name, chart symbol or connection mode. Only what you set is sent. A
    new password clears [login_failed]. *)

val disconnect : t -> (unit, Error.t) result
(** Remove the account and its stored credentials. Open positions stay open at the broker. *)

val capabilities : t -> (capabilities, Error.t) result
(** What this account's platform supports. Never connects the account. *)

val summary : t -> (account_summary, Error.t) result
(** Balance, positions and pending orders in one round trip. *)

val info : t -> (account_snapshot, Error.t) result
(** Balance, equity and margin: [summary] without the lists. *)

val health : ?wake:bool -> t -> (health, Error.t) result
(** Connected to the broker and allowed to trade right now, with the last round trip. [~wake:false]
    answers without logging the account in. *)

(** {1 Reading} *)

val positions : t -> (position list, Error.t) result
val orders : t -> (order list, Error.t) result

val executions : t -> ?from:string -> ?to_:string -> unit -> (execution list, Error.t) result
(** Fills, including closes. [from] and [to_] are Unix milliseconds or ISO 8601; without them, the
    last 24 hours. *)

val order_history :
  t -> ?from:string -> ?to_:string -> unit -> (historical_order list, Error.t) result
(** Finished orders (filled, cancelled, rejected, expired), newest last. *)

val quote : t -> string -> (quote, Error.t) result
(** The latest bid and ask. To follow a price, use {!Connected.ticks} instead of polling this. *)

val candles :
  t ->
  ?from:string ->
  ?to_:string ->
  ?count:int ->
  timeframe:timeframe ->
  string ->
  (candle list, Error.t) result
(** Price history, newest last: the latest [count], or a range with [from] and [to_] (not both ways
    at once). At most 5,000 candles per call. *)

val instruments : t -> (instrument list, Error.t) result
(** Digits, lot limits, and whether each symbol is tradable right now. *)

val margin_for :
  t ->
  ?price:float ->
  symbol:string ->
  side:side ->
  volume:float ->
  unit ->
  (margin_estimate, Error.t) result
(** The margin an order would tie up, in the account currency. Without [price], at the market. *)

val profit_for :
  t ->
  symbol:string ->
  side:side ->
  volume:float ->
  open_:float ->
  close:float ->
  unit ->
  (profit_estimate, Error.t) result
(** Profit or loss between two prices, in the account currency. Sizes a stop from a risk amount. *)

(** {1 Symbols} *)

val symbols : t -> ?q:string -> ?all:bool -> unit -> (symbol_list, Error.t) result
(** What this account can trade, with both spellings. [~all:true] adds instruments no canonical name
    covers; [q] filters by either name. *)

val resolve_symbol : t -> string -> (resolved_symbol, Error.t) result
(** What one name resolves to here. [place_order] resolves too; this is for looking. *)

val set_symbol_override : t -> string -> string option -> (resolved_symbol option, Error.t) result
(** [set_symbol_override account canonical (Some broker_symbol)] pins a name to a broker symbol;
    [None] hands it back. Yours always wins. *)

val set_symbol_map : t -> symbol_map -> (symbol_list, Error.t) result
(** Replace the account's symbol map: canonical name → spellings to try, in order. An empty map
    clears it. *)

(** {1 Trading}

    Every call here sends an idempotency key, made for you when you pass none. That is what makes a
    retry safe: the same key returns the first result instead of acting twice. Pass your own stable
    [key] if you retry across restarts of your program.

    Each stop is given one way only: a price ([stop_loss]), a distance in pips ([stop_loss_pips]) or
    a percent of the entry price ([stop_loss_percent]). The same for take profit. The result carries
    the stops as prices.

    [ok = false] on a result is the broker declining, with its reason in [message]: an answer, not
    an [Error]. *)

val place_order :
  t ->
  ?kind:order_kind ->
  ?price:float ->
  ?stop_loss:float ->
  ?take_profit:float ->
  ?stop_loss_pips:float ->
  ?stop_loss_percent:float ->
  ?take_profit_pips:float ->
  ?take_profit_percent:float ->
  ?comment:string ->
  ?magic:int ->
  ?key:string ->
  symbol:string ->
  side:side ->
  volume:float ->
  unit ->
  (order_result, Error.t) result
(** Place an order. [kind] defaults to [Market]; [Limit] and [Stop] need a [price].
    {[
    Account.place_order account ~symbol:"XAUUSD" ~side:Buy ~volume:0.1 ~stop_loss_pips:50. ()
    ]} *)

val check_order :
  t ->
  ?kind:order_kind ->
  ?price:float ->
  ?stop_loss:float ->
  ?take_profit:float ->
  ?stop_loss_pips:float ->
  ?stop_loss_percent:float ->
  ?take_profit_pips:float ->
  ?take_profit_percent:float ->
  ?comment:string ->
  ?magic:int ->
  symbol:string ->
  side:side ->
  volume:float ->
  unit ->
  (order_check, Error.t) result
(** What the broker would say to this order, margin included, without sending it. *)

val modify_order :
  t ->
  ?price:float ->
  ?stop_loss:float ->
  ?take_profit:float ->
  ?stop_loss_pips:float ->
  ?stop_loss_percent:float ->
  ?take_profit_pips:float ->
  ?take_profit_percent:float ->
  ?key:string ->
  string ->
  (order_result, Error.t) result
(** Move a pending order's price or stops, by ticket. What you leave out is kept. *)

val cancel_order : t -> ?key:string -> string -> (order_result, Error.t) result
(** Cancel a pending order by ticket. *)

val modify_position :
  t ->
  ?stop_loss:float ->
  ?take_profit:float ->
  ?stop_loss_pips:float ->
  ?stop_loss_percent:float ->
  ?take_profit_pips:float ->
  ?take_profit_percent:float ->
  ?key:string ->
  string ->
  (order_result, Error.t) result
(** Move an open position's stops, by ticket. [0.] removes a stop. *)

val close_position :
  t -> ?volume:float -> ?percent:float -> ?key:string -> string -> (order_result, Error.t) result
(** Close at market: all of it, some lots ([volume]) or a share ([percent], above 0 and at most 100,
    rounded down to the symbol's lot step). The result's [volume] is the lots closed. *)

val close_positions :
  t ->
  ?symbol:string ->
  ?filter:close_filter ->
  ?percent:float ->
  ?key:string ->
  unit ->
  (close_summary, Error.t) result
(** Close everything, or one symbol, or only the winners or losers. Closes the broker accepted but
    had not confirmed come back in [pending]: they are not failures. *)

val close_all : t -> ?symbol:string -> ?key:string -> unit -> (close_summary, Error.t) result
val close_profitable : t -> ?symbol:string -> ?key:string -> unit -> (close_summary, Error.t) result
val close_losing : t -> ?symbol:string -> ?key:string -> unit -> (close_summary, Error.t) result

(** {1 TradingView alerts} *)

val webhook : t -> (webhook, Error.t) result
(** The account's TradingView webhook: its URL, settings and messages ready to paste. *)

val rotate_webhook : t -> (webhook, Error.t) result
(** Turn the webhook on, or replace its URL. The old URL stops working at once. *)

val set_webhook_settings :
  t ->
  ?default_volume:float option ->
  ?max_volume:float option ->
  ?close_opposite:bool ->
  ?symbols:string_map ->
  unit ->
  (webhook, Error.t) result
(** Change some settings; the rest stay as they are. [~default_volume:None] clears a lot size. *)

val disable_webhook : t -> (unit, Error.t) result
(** Turn the webhook off. Alerts sent to its URL stop trading at once. *)

val webhook_deliveries : t -> (webhook_delivery list, Error.t) result
(** The last 200 alerts this account received, newest first, with what each did. *)

(**/**)

val make : Core.t -> string -> socket:bool -> t
val client : t -> Core.t
val rest : t -> t
