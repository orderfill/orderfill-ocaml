(** Every object the OrderFill API returns.

    Field names are snake_case here and camelCase on the wire. Fields the server adds later are
    ignored, so a newer API never breaks an older client. Times are Unix milliseconds unless a field
    says otherwise; tickets are strings. *)

open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type json = Yojson.Safe.t
(** Any JSON value, kept as it came. *)

let json_of_yojson (j : Yojson.Safe.t) : json = j
let yojson_of_json (j : json) : Yojson.Safe.t = j

(* One enum: its wire spellings, and converters built from them. *)
let enum what table =
  let to_string v = List.assoc v table in
  let of_string s = List.find_map (fun (v, wire) -> if wire = s then Some v else None) table in
  let of_yojson j =
    match j with
    | `String s -> (
        match of_string s with
        | Some v -> v
        | None -> Ppx_yojson_conv_lib.Yojson_conv.of_yojson_error ("unknown " ^ what ^ ": " ^ s) j)
    | _ -> Ppx_yojson_conv_lib.Yojson_conv.of_yojson_error (what ^ " must be a string") j
  in
  (to_string, of_string, of_yojson, fun v -> `String (to_string v))

(** {1 Enumerations}

    Each has [x_to_string] (the API's spelling) and [x_of_string]. *)

type platform = Mt5 | Mt4

let platform_to_string, platform_of_string, platform_of_yojson, yojson_of_platform =
  enum "platform" [ (Mt5, "mt5"); (Mt4, "mt4") ]

type transport = Auto | Ea | Api  (** How OrderFill reaches the account. Leave it on [Auto]. *)

let transport_to_string, transport_of_string, transport_of_yojson, yojson_of_transport =
  enum "transport" [ (Auto, "auto"); (Ea, "ea"); (Api, "api") ]

type side = Buy | Sell

let side_to_string, side_of_string, side_of_yojson, yojson_of_side =
  enum "side" [ (Buy, "buy"); (Sell, "sell") ]

type order_kind = Market | Limit | Stop

let order_kind_to_string, order_kind_of_string, order_kind_of_yojson, yojson_of_order_kind =
  enum "order kind" [ (Market, "market"); (Limit, "limit"); (Stop, "stop") ]

type key_scope = Read | Trade

let key_scope_to_string, key_scope_of_string, key_scope_of_yojson, yojson_of_key_scope =
  enum "key scope" [ (Read, "read"); (Trade, "trade") ]

type margin_mode = Hedging | Netting

let margin_mode_to_string, margin_mode_of_string, margin_mode_of_yojson, yojson_of_margin_mode =
  enum "margin mode" [ (Hedging, "hedging"); (Netting, "netting") ]

type entry = In | Out | In_out  (** A fill opened a position, closed one, or reversed it. *)

let entry_to_string, entry_of_string, entry_of_yojson, yojson_of_entry =
  enum "entry" [ (In, "in"); (Out, "out"); (In_out, "inout") ]

type close_filter = All | Profitable | Losing

let close_filter_to_string, close_filter_of_string, close_filter_of_yojson, yojson_of_close_filter =
  enum "close filter" [ (All, "all"); (Profitable, "profitable"); (Losing, "losing") ]

type timeframe = M1 | M5 | M15 | M30 | H1 | H4 | D1 | W1

let timeframe_to_string, timeframe_of_string, timeframe_of_yojson, yojson_of_timeframe =
  enum "timeframe"
    [
      (M1, "M1");
      (M5, "M5");
      (M15, "M15");
      (M30, "M30");
      (H1, "H1");
      (H4, "H4");
      (D1, "D1");
      (W1, "W1");
    ]

type stream_name =
  | Positions
  | Orders
  | Executions
  | Account
  | Ticks  (** The live streams. [Ticks] needs a symbol. *)

let stream_name_to_string, stream_name_of_string, stream_name_of_yojson, yojson_of_stream_name =
  enum "stream"
    [
      (Positions, "positions");
      (Orders, "orders");
      (Executions, "executions");
      (Account, "account");
      (Ticks, "ticks");
    ]

type string_map = (string * string) list
(** A JSON object of strings, in the server's order. *)

let string_map_of_yojson = function
  | `Assoc fields -> List.map (fun (k, v) -> (k, string_of_yojson v)) fields
  | j -> Ppx_yojson_conv_lib.Yojson_conv.of_yojson_error "expected an object" j

let yojson_of_string_map (m : string_map) = `Assoc (List.map (fun (k, v) -> (k, `String v)) m)

type symbol_map = (string * string list) list
(** Canonical name → this broker's spellings, tried in order. At most 5 per name. *)

let symbol_map_of_yojson = function
  | `Assoc fields -> List.map (fun (k, v) -> (k, list_of_yojson string_of_yojson v)) fields
  | j -> Ppx_yojson_conv_lib.Yojson_conv.of_yojson_error "expected an object" j

let yojson_of_symbol_map (m : symbol_map) =
  `Assoc (List.map (fun (k, v) -> (k, `List (List.map (fun s -> `String s) v))) m)

(** {1 Brokers} *)

type broker = {
  slug : string;
  name : string;
  popular : bool;
  connectable : bool;
      (** Whether an account on this broker will connect today. When false you can still add the
          account; it starts working once the broker is set up. *)
  logo_url : string option; [@key "logoUrl"] [@default None]
  default_symbol : string option; [@key "defaultSymbol"] [@default None]
  server_prefixes : string list; [@key "serverPrefixes"] [@default []]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type broker_server = { name : string; kind : string; verified : bool }
[@@deriving yojson] [@@yojson.allow_extra_fields]

type broker_match = {
  broker : broker option; [@default None]
      (** [None] when the broker is not catalogued: not a refusal. *)
  servers : broker_server list;
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

(** {1 Accounts} *)

type account = {
  id : string;
  platform : platform;
  login : string;
  server : string;
  transport : transport;
  label : string option; [@default None]
  status : string;
  chart_symbol : string option; [@key "chartSymbol"] [@default None]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type connect_result = {
  account : account;
  notice : string option; [@default None]
      (** Set when the account was saved but cannot connect yet. Show it. *)
  created : bool; [@default false]
      (** False when this login was already added: the same account again. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** What [add_account] returns. *)

type account_snapshot = {
  login : string;
  currency : string;
  balance : float;
  equity : float;
  margin : float;
  margin_free : float; [@key "marginFree"]
  profit : float;
  leverage : float;  (** 100 means 1:100. *)
  credit : float;
  margin_level : float option; [@key "marginLevel"] [@default None]
      (** Equity over margin, in percent. [None] with no margin in use. *)
  margin_mode : margin_mode; [@key "marginMode"]
      (** Under netting an opposite order shrinks the position instead of opening a second. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

(** {1 Positions, orders and fills}

    Every object that names an instrument carries both names: [symbol] is the canonical one where
    one exists (else the broker's), [broker_symbol] is exactly what the broker calls it. Either is
    valid to send back. *)

type position = {
  ticket : string;
  symbol : string;
  broker_symbol : string; [@key "brokerSymbol"]
  side : side;
  volume : float;
  open_price : float; [@key "openPrice"]
  current_price : float; [@key "currentPrice"]
  stop_loss : float option; [@key "stopLoss"] [@default None]
  take_profit : float option; [@key "takeProfit"] [@default None]
  profit : float;
  swap : float;  (** Overnight financing charged so far. *)
  opened_at : int; [@key "openedAt"]
  initial_stop_loss : float option; [@key "initialStopLoss"] [@default None]
      (** The stop it was opened with through OrderFill. [None] when opened elsewhere. *)
  initial_take_profit : float option; [@key "initialTakeProfit"] [@default None]
  magic : int; [@default 0]  (** The MetaTrader magic number (0 when none). *)
  comment : string; [@default ""]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type order = {
  ticket : string;
  symbol : string;
  broker_symbol : string; [@key "brokerSymbol"]
  side : side;
  kind : order_kind;
  volume : float;
  price : float option; [@default None]
  stop_loss : float option; [@key "stopLoss"] [@default None]
  take_profit : float option; [@key "takeProfit"] [@default None]
  placed_at : int; [@key "placedAt"]
  magic : int; [@default 0]
  comment : string; [@default ""]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** A pending order. *)

type historical_order = {
  ticket : string;
  position_ticket : string option; [@key "positionTicket"] [@default None]
      (** The position a filled order opened or closed. *)
  symbol : string;
  broker_symbol : string; [@key "brokerSymbol"]
  side : side;
  kind : order_kind;
  volume : float;
  price : float option; [@default None]
  stop_loss : float option; [@key "stopLoss"] [@default None]
  take_profit : float option; [@key "takeProfit"] [@default None]
  state : string;
      (** ["filled"], ["partial"], ["cancelled"], ["rejected"], ["expired"] or ["other"]. *)
  placed_at : int; [@key "placedAt"]
  done_at : int option; [@key "doneAt"] [@default None]
  magic : int; [@default 0]
  comment : string; [@default ""]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** A finished order: filled, cancelled, rejected or expired. *)

type execution = {
  id : string;
  ticket : string;  (** The position this fill belongs to. *)
  symbol : string;
  broker_symbol : string; [@key "brokerSymbol"]
  side : side;
  volume : float;
  price : float;
  profit : float;
  commission : float;
  swap : float;
  fee : float;
  entry : entry;
  order_ticket : string; [@key "orderTicket"]  (** The order that produced this fill. *)
  reason : string option; [@default None]
      (** Why it happened: ["client"], ["manual"], ["expert"], ["sl"], ["tp"], ["stopout"] or
          ["other"]. *)
  at : int;
  magic : int; [@default 0]
  comment : string; [@default ""]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** One fill. *)

type account_summary = {
  account : account_snapshot;
  positions : position list;
  orders : order list;
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

(** {1 Prices and instruments} *)

type quote = {
  symbol : string;
  broker_symbol : string; [@key "brokerSymbol"]
  bid : float;
  ask : float;
  time : int;
  approximate_time : bool; [@key "approximateTime"] [@default false]
      (** MT4 times are whole seconds: such a quote looks up to a second older than it is. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type candle = {
  time : int;
  open_ : float; [@key "open"]
  high : float;
  low : float;
  close : float;
  volume : float;
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type instrument = {
  symbol : string;
  broker_symbol : string; [@key "brokerSymbol"]
  description : string;
  digits : int;
  min_volume : float; [@key "minVolume"]
  max_volume : float; [@key "maxVolume"]
  volume_step : float; [@key "volumeStep"]
  contract_size : float; [@key "contractSize"]  (** Units in one lot. *)
  tick_size : float; [@key "tickSize"]  (** The smallest price move. *)
  tick_value : float; [@key "tickValue"]
      (** What one tick is worth for one lot, in the account currency. *)
  swap_long : float; [@key "swapLong"]
  swap_short : float; [@key "swapShort"]
  base_currency : string; [@key "baseCurrency"]
  profit_currency : string; [@key "profitCurrency"]
  margin_currency : string; [@key "marginCurrency"]
  tradable : bool;
  stops_level : float option; [@key "stopsLevel"] [@default None]
      (** How close to the price, in points, a stop may be set. 0 is no limit. *)
  freeze_level : float option; [@key "freezeLevel"] [@default None]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type connecting = {
  stage : string;  (** In order: ["preparing"], ["finding_server"], ["logging_in"]. *)
  started_at : int; [@key "startedAt"]
  attempt : int;  (** Which try this is, from 1. *)
  slow : bool option; [@default None]  (** True when the broker is slower to answer than usual. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** What a connect under way is doing. *)

type health = {
  connected : bool;
  trade_allowed : bool; [@key "tradeAllowed"]
  ping_ms : float option; [@key "pingMs"] [@default None]
      (** The last measured round trip to the broker. *)
  build : int;
  state : string option; [@default None]
  connecting : connecting option; [@default None]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** Whether the account can trade right now. *)

type margin_estimate = {
  margin : float;  (** In the account currency. *)
  price : float;  (** The price it was worked out at. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type profit_estimate = { profit : float  (** In the account currency; negative is a loss. *) }
[@@deriving yojson] [@@yojson.allow_extra_fields]

(** {1 Results of trading calls} *)

type order_timings = {
  total_ms : float; [@key "totalMs"]
  platform_ms : float; [@key "platformMs"]
  engine_ms : float; [@key "engineMs"]
  broker_ms : float; [@key "brokerMs"]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** Where an order's time went, in milliseconds: the whole call on OrderFill's side, and its parts.
*)

type order_result = {
  ok : bool;
      (** False is the broker declining (market closed, no margin): an answer, not an error. *)
  ticket : string option; [@default None]
  price : float option; [@default None]
  message : string;
  remaining_ticket : string option; [@key "remainingTicket"] [@default None]
      (** MT4 only: after a partial close, the ticket the rest of the position now has. *)
  timings : order_timings option; [@default None]
  stop_loss : float option; [@key "stopLoss"] [@default None]
      (** The stop loss price that was set. *)
  take_profit : float option; [@key "takeProfit"] [@default None]
  volume : float option; [@default None]  (** The lots a close actually closed. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type order_check = {
  ok : bool;
  margin : float option; [@default None]
  margin_free : float option; [@key "marginFree"] [@default None]
  message : string;
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** What the broker would say to an order, without sending it. *)

type close_failure = { ticket : string; message : string }
[@@deriving yojson] [@@yojson.allow_extra_fields]

type close_summary = {
  ok : bool;
  requested : int;
  closed : int;
  pending : string list;  (** Accepted by the broker, not yet confirmed. Not failures. *)
  failures : close_failure list;
  message : string;
  timings : order_timings option; [@default None]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

(** {1 Symbols} *)

type capabilities = {
  quotes : bool; [@default false]
  candles : bool; [@default false]
  ticks : bool; [@default false]
  executions : bool; [@default false]
  pending_orders : bool; [@key "pendingOrders"] [@default false]
  order_check : bool; [@key "orderCheck"] [@default false]
  close_filters : bool; [@key "closeFilters"] [@default false]
  raw_symbols : bool; [@key "rawSymbols"] [@default false]
  modify_order : bool; [@key "modifyOrder"] [@default false]
  health : bool; [@default false]
  calc : bool; [@default false]  (** [margin_for] and [profit_for]. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** What an account's platform supports. *)

type resolved_symbol = {
  canonical : string option; [@default None]
      (** [None] for an instrument no canonical name covers; trade it by [broker_symbol]. *)
  broker_symbol : string; [@key "brokerSymbol"]
  tradable : bool;
  how : string;  (** ["override"], ["exact"], ["affix"], ["prefix"], ["currency"] or ["raw"]. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type unresolved = { canonical : string; reason : string }
[@@deriving yojson] [@@yojson.allow_extra_fields]

type symbol_list = {
  affix : string;  (** The suffix this account's broker uses. Empty for none. *)
  symbols : resolved_symbol list;
  unresolved : unresolved list;
      (** Names that were not mapped, and why. Deliberately not guessed at. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

(** {1 Team and keys} *)

type plan_limits = {
  code : string;
  name : string;
  account_cap : int; [@key "accountCap"]
  session_cap : int; [@key "sessionCap"]
  reads_per_second : int option; [@key "readsPerSecond"] [@default None]  (** [None] is no limit. *)
  read_burst : int; [@key "readBurst"]
  orders_per_second : int; [@key "ordersPerSecond"]
  stream_interval_floor_ms : int; [@key "streamIntervalFloorMs"]
  idle_seconds : int; [@key "idleSeconds"]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type team_info = {
  id : string;
  name : string;
  personal : bool;
  plan : string;
  your_role : string; [@key "yourRole"]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type team_member = {
  user_id : string; [@key "userId"]
  username : string;
  email : string;
  role : string;
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type team = { team : team_info; limits : plan_limits; members : team_member list }
[@@deriving yojson] [@@yojson.allow_extra_fields]

type team_membership = { id : string; name : string; personal : bool; plan : string; role : string }
[@@deriving yojson] [@@yojson.allow_extra_fields]

type invoice = {
  id : string;
  period : string;
  plan_code : string; [@key "planCode"]
  status : string;
  subtotal_cents : int; [@key "subtotalCents"]
  paid_at : string option; [@key "paidAt"] [@default None]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type api_key = {
  id : string;
  name : string;
  prefix : string;
  scope : key_scope;
  last_used_at : string option; [@key "lastUsedAt"] [@default None]
  revoked_at : string option; [@key "revokedAt"] [@default None]
  created_at : string; [@key "createdAt"]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type minted_key = {
  id : string;
  name : string;
  prefix : string;
  scope : key_scope;
  key : string;  (** The whole key. Shown once. Store it now. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

(** {1 TradingView alerts} *)

type webhook_settings = {
  default_volume : float option; [@key "defaultVolume"] [@default None]
      (** Lots when an alert gives none. [None]: the symbol's smallest. *)
  max_volume : float option; [@key "maxVolume"] [@default None]
      (** An alert asking for more lots than this trades nothing. [None]: no limit. *)
  close_opposite : bool; [@key "closeOpposite"]
      (** A buy closes this symbol's sells first, and a sell its buys. On by default. *)
  symbols : string_map; [@default []]  (** TradingView names → the name to trade. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type webhook_messages = { buy : string; sell : string; close_all : string [@key "closeAll"] }
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** Ready to paste into an alert placed by hand. *)

type webhook = {
  enabled : bool;
  url : string option; [@default None]
      (** Paste into the alert's Webhook URL box. A secret: anyone with it can trade the account. *)
  settings : webhook_settings;
  messages : webhook_messages option; [@default None]
  example : json option; [@default None]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type webhook_delivery = {
  id : string;
  account_id : string; [@key "accountId"]
  status : string;  (** ["received"], ["executing"], ["filled"], ["failed"] or ["rejected"]. *)
  action : string option; [@default None]
  payload : json option; [@default None]
  result : json option; [@default None]
  error : string option; [@default None]
  received_at : string; [@key "receivedAt"]
  done_at : string option; [@key "doneAt"] [@default None]
  latency_ms : int option; [@key "latencyMs"] [@default None]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** One alert the webhook received, and what became of it. *)

(** {1 Groups} *)

(** How many lots an account in a group trades: what the alert says (for copying, the master's
    lots), always the same, a multiple, or (copying) by balance against the master's. *)
type lots = Alert | Fixed of float | Times of float | Balance

let lots_of_yojson j =
  let open Yojson.Safe.Util in
  let value () = match member "value" j with `Int i -> float_of_int i | `Float f -> f | _ -> 0. in
  match member "mode" j with
  | `String "alert" -> Alert
  | `String "fixed" -> Fixed (value ())
  | `String "times" -> Times (value ())
  | `String "balance" -> Balance
  | _ -> Ppx_yojson_conv_lib.Yojson_conv.of_yojson_error "unknown lots mode" j

let yojson_of_lots = function
  | Alert -> `Assoc [ ("mode", `String "alert") ]
  | Fixed v -> `Assoc [ ("mode", `String "fixed"); ("value", `Float v) ]
  | Times v -> `Assoc [ ("mode", `String "times"); ("value", `Float v) ]
  | Balance -> `Assoc [ ("mode", `String "balance") ]

type group_account = {
  account_id : string; [@key "accountId"]
  name : string;
  enabled : bool;
  lots : lots;
  max_daily_loss : float option; [@key "maxDailyLoss"] [@default None]
      (** Copy groups: copying to it pauses after it loses this much in a day. *)
  paused_reason : string option; [@key "pausedReason"] [@default None]
      (** Why OrderFill switched it off by itself, in plain words. *)
}
[@@deriving yojson] [@@yojson.allow_extra_fields]

type group_master = { account_id : string; [@key "accountId"] name : string }
[@@deriving yojson] [@@yojson.allow_extra_fields]

type group = {
  id : string;
  name : string;
  kind : string;  (** ["tradingview"] or ["copy"]. *)
  state : string;  (** ["on"] or ["paused"]. *)
  url : string option; [@default None]  (** TradingView groups: paste into every alert. A secret. *)
  settings : webhook_settings;
  master : group_master option; [@default None]
  practice : bool;
  copy_existing : bool; [@key "copyExisting"]
  accounts : group_account list;
  created_at : string; [@key "createdAt"]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** A TradingView group (one URL, many accounts) or a copy group (a master, copied to the rest). *)

type copied_trade = {
  id : string;
  master_account_id : string; [@key "masterAccountId"]
  master_ticket : string; [@key "masterTicket"]
  follower_account_id : string; [@key "followerAccountId"]
  follower_ticket : string option; [@key "followerTicket"] [@default None]
  symbol : string;
  side : string;
  master_volume : float; [@key "masterVolume"]
  follower_volume : float option; [@key "followerVolume"] [@default None]
  state : string;  (** ["open"], ["closed"], ["skipped"], ["failed"] or ["practice"]. *)
  reason : string option; [@default None]
  latency_ms : int option; [@key "latencyMs"] [@default None]
  opened_at : string; [@key "openedAt"]
  closed_at : string option; [@key "closedAt"] [@default None]
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** One master trade, copied to one account. *)

type copy_event = {
  id : string;
  follower_account_id : string option; [@key "followerAccountId"] [@default None]
  master_ticket : string option; [@key "masterTicket"] [@default None]
  kind : string;
  message : string;
  latency_ms : int option; [@key "latencyMs"] [@default None]
  at : string;
}
[@@deriving yojson] [@@yojson.allow_extra_fields]
(** What a copy group did, in plain words. *)
