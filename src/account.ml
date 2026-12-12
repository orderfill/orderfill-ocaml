open Core
open Types

type t = { client : Core.t; id : string; socket : bool }

let make client id ~socket = { client; id; socket }
let id t = t.id
let client t = t.client

(* The same account with its trading calls kept on REST. *)
let rest t = { t with socket = false }
let path t suffix = "/accounts/" ^ Http.encode t.id ^ suffix
let req = Http.request
let range from to_ = params [ ("from", from); ("to", to_) ]
let get t = field t.client (req "GET" (path t "")) "account" account_of_yojson

let update t ?password ?label ?chart_symbol ?transport () =
  let body =
    obj
      [
        ("password", str password);
        ("label", str label);
        ("chartSymbol", str chart_symbol);
        ("transport", Option.map yojson_of_transport transport);
      ]
  in
  field t.client (req "PATCH" (path t "") ~body) "account" account_of_yojson

let disconnect t = unit t.client (req "DELETE" (path t ""))

let capabilities t =
  field t.client (req "GET" (path t "/capabilities")) "capabilities" capabilities_of_yojson

let summary t = whole t.client (req "GET" (path t "/summary")) account_summary_of_yojson

let health ?(wake = true) t =
  let query = if wake then [] else [ ("wake", "false") ] in
  field t.client (req "GET" (path t "/health") ~query) "health" health_of_yojson

let info t = Result.map (fun (s : account_summary) -> s.account) (summary t)

let positions t =
  field t.client (req "GET" (path t "/positions")) "positions" (items position_of_yojson)

let orders t = field t.client (req "GET" (path t "/orders")) "orders" (items order_of_yojson)

let executions t ?from ?to_ () =
  field t.client
    (req "GET" (path t "/executions") ~query:(range from to_))
    "executions" (items execution_of_yojson)

let order_history t ?from ?to_ () =
  field t.client
    (req "GET" (path t "/orders/history") ~query:(range from to_))
    "orders"
    (items historical_order_of_yojson)

let quote t symbol =
  field t.client (req "GET" (path t ("/quotes/" ^ Http.encode symbol))) "quote" quote_of_yojson

let candles t ?from ?to_ ?count ~timeframe symbol =
  let query =
    range from to_
    @ [ ("timeframe", timeframe_to_string timeframe) ]
    @ params [ ("count", Option.map string_of_int count) ]
  in
  field t.client
    (req "GET" (path t ("/candles/" ^ Http.encode symbol)) ~query)
    "candles" (items candle_of_yojson)

let instruments t =
  field t.client (req "GET" (path t "/instruments")) "instruments" (items instrument_of_yojson)

let margin_for t ?price ~symbol ~side ~volume () =
  let body =
    obj
      [
        ("symbol", str (Some symbol));
        ("side", Some (yojson_of_side side));
        ("volume", num (Some volume));
        ("price", num price);
      ]
  in
  whole t.client (req "POST" (path t "/margin") ~body) margin_estimate_of_yojson

let profit_for t ~symbol ~side ~volume ~open_ ~close () =
  let body =
    `Assoc
      [
        ("symbol", `String symbol);
        ("side", yojson_of_side side);
        ("volume", `Float volume);
        ("open", `Float open_);
        ("close", `Float close);
      ]
  in
  whole t.client (req "POST" (path t "/profit") ~body) profit_estimate_of_yojson

let symbols t ?q ?(all = false) () =
  let query = params [ ("q", q); ("all", if all then Some "true" else None) ] in
  whole t.client (req "GET" (path t "/symbols") ~query) symbol_list_of_yojson

let resolve_symbol t symbol =
  field t.client
    (req "GET" (path t ("/symbols/" ^ Http.encode symbol)))
    "symbol" resolved_symbol_of_yojson

let set_symbol_override t canonical broker_symbol =
  let body =
    `Assoc [ ("brokerSymbol", match broker_symbol with Some s -> `String s | None -> `Null) ]
  in
  field t.client
    (req "PUT" (path t ("/symbols/" ^ Http.encode canonical)) ~body)
    "symbol"
    (function `Null -> None | j -> Some (resolved_symbol_of_yojson j))

let set_symbol_map t map =
  let body = `Assoc [ ("symbolMap", yojson_of_symbol_map map) ] in
  whole t.client (req "PUT" (path t "/symbols") ~body) symbol_list_of_yojson

(* TradingView alerts *)

let webhook t = field t.client (req "GET" (path t "/webhook")) "webhook" webhook_of_yojson

let rotate_webhook t =
  field t.client (req "POST" (path t "/webhook/rotate")) "webhook" webhook_of_yojson

let set_webhook_settings t ?default_volume ?max_volume ?close_opposite ?symbols () =
  let clearable = Option.map (function Some v -> `Float v | None -> `Null) in
  let body =
    obj
      [
        ("defaultVolume", clearable default_volume);
        ("maxVolume", clearable max_volume);
        ("closeOpposite", bool close_opposite);
        ("symbols", Option.map yojson_of_string_map symbols);
      ]
  in
  field t.client (req "PATCH" (path t "/webhook") ~body) "webhook" webhook_of_yojson

let disable_webhook t = unit t.client (req "DELETE" (path t "/webhook"))

let webhook_deliveries t =
  field t.client
    (req "GET" (path t "/webhook/deliveries"))
    "deliveries"
    (items webhook_delivery_of_yojson)

(* Trading.

   Every call below that changes the account sends an idempotency key, made here when the
   caller gives none. That is what makes a retry after a dropped connection safe: the same
   key returns the first result instead of acting twice. *)

let key_or_new = function Some key -> key | None -> new_key ()

(* The socket form of a trading call: the same fields, plus the account and the key. *)
let ws t meth key fields =
  let fields = match fields with `Assoc fields -> fields | _ -> [] in
  (meth, `Assoc (fields @ [ ("accountId", `String t.id); ("idempotencyKey", `String key) ]))

let order_body ~symbol ~side ~volume ?(kind = Market) ?price ?stop_loss ?take_profit ?stop_loss_pips
    ?stop_loss_percent ?take_profit_pips ?take_profit_percent ?comment ?magic () =
  obj
    [
      ("symbol", str (Some symbol));
      ("side", Some (yojson_of_side side));
      ("volume", num (Some volume));
      ("kind", Some (yojson_of_order_kind kind));
      ("price", num price);
      ("stopLoss", num stop_loss);
      ("takeProfit", num take_profit);
      ("stopLossPips", num stop_loss_pips);
      ("stopLossPercent", num stop_loss_percent);
      ("takeProfitPips", num take_profit_pips);
      ("takeProfitPercent", num take_profit_percent);
      ("comment", str comment);
      ("magic", int magic);
    ]

let place_order t ?kind ?price ?stop_loss ?take_profit ?stop_loss_pips ?stop_loss_percent
    ?take_profit_pips ?take_profit_percent ?comment ?magic ?key ~symbol ~side ~volume () =
  let body =
    order_body ~symbol ~side ~volume ?kind ?price ?stop_loss ?take_profit ?stop_loss_pips
      ?stop_loss_percent ?take_profit_pips ?take_profit_percent ?comment ?magic ()
  in
  let key = key_or_new key in
  trade t.client ~socket:t.socket (ws t "orders.place" key body)
    (req "POST" (path t "/orders") ~body ~key)
    order_result_of_yojson

let check_order t ?kind ?price ?stop_loss ?take_profit ?stop_loss_pips ?stop_loss_percent
    ?take_profit_pips ?take_profit_percent ?comment ?magic ~symbol ~side ~volume () =
  let body =
    order_body ~symbol ~side ~volume ?kind ?price ?stop_loss ?take_profit ?stop_loss_pips
      ?stop_loss_percent ?take_profit_pips ?take_profit_percent ?comment ?magic ()
  in
  field t.client (req "POST" (path t "/orders/check") ~body) "check" order_check_of_yojson

let cancel_order t ?key ticket =
  let key = key_or_new key in
  trade t.client ~socket:t.socket
    (ws t "orders.cancel" key (`Assoc [ ("ticket", `String ticket) ]))
    (req "DELETE" (path t ("/orders/" ^ Http.encode ticket)) ~key)
    order_result_of_yojson

let stops ?stop_loss ?take_profit ?stop_loss_pips ?stop_loss_percent ?take_profit_pips
    ?take_profit_percent () =
  [
    ("stopLoss", num stop_loss);
    ("stopLossPips", num stop_loss_pips);
    ("stopLossPercent", num stop_loss_percent);
    ("takeProfit", num take_profit);
    ("takeProfitPips", num take_profit_pips);
    ("takeProfitPercent", num take_profit_percent);
  ]

let with_ticket ticket = function
  | `Assoc fields -> `Assoc (fields @ [ ("ticket", `String ticket) ])
  | j -> j

let modify_order t ?price ?stop_loss ?take_profit ?stop_loss_pips ?stop_loss_percent
    ?take_profit_pips ?take_profit_percent ?key ticket =
  let body =
    obj
      (("price", num price)
      :: stops ?stop_loss ?take_profit ?stop_loss_pips ?stop_loss_percent ?take_profit_pips
           ?take_profit_percent ())
  in
  let key = key_or_new key in
  trade t.client ~socket:t.socket
    (ws t "orders.modify" key (with_ticket ticket body))
    (req "PATCH" (path t ("/orders/" ^ Http.encode ticket)) ~body ~key)
    order_result_of_yojson

let modify_position t ?stop_loss ?take_profit ?stop_loss_pips ?stop_loss_percent ?take_profit_pips
    ?take_profit_percent ?key ticket =
  let body =
    obj
      (stops ?stop_loss ?take_profit ?stop_loss_pips ?stop_loss_percent ?take_profit_pips
         ?take_profit_percent ())
  in
  let key = key_or_new key in
  trade t.client ~socket:t.socket
    (ws t "positions.modify" key (with_ticket ticket body))
    (req "PATCH" (path t ("/positions/" ^ Http.encode ticket)) ~body ~key)
    order_result_of_yojson

let close_position t ?volume ?percent ?key ticket =
  let key = key_or_new key in
  let query =
    params [ ("volume", Option.map number volume); ("percent", Option.map number percent) ]
  in
  trade t.client ~socket:t.socket
    (ws t "positions.close" key
       (obj [ ("ticket", str (Some ticket)); ("volume", num volume); ("percent", num percent) ]))
    (req "DELETE" (path t ("/positions/" ^ Http.encode ticket)) ~query ~key)
    order_result_of_yojson

let close_positions t ?symbol ?filter ?percent ?key () =
  let key = key_or_new key in
  let filter = Option.map close_filter_to_string filter in
  let query =
    params [ ("symbol", symbol); ("filter", filter); ("percent", Option.map number percent) ]
  in
  trade t.client ~socket:t.socket
    (ws t "positions.closeAll" key
       (obj [ ("symbol", str symbol); ("filter", str filter); ("percent", num percent) ]))
    (req "DELETE" (path t "/positions") ~query ~key)
    close_summary_of_yojson

let close_all t ?symbol ?key () = close_positions t ?symbol ~filter:All ?key ()
let close_profitable t ?symbol ?key () = close_positions t ?symbol ~filter:Profitable ?key ()
let close_losing t ?symbol ?key () = close_positions t ?symbol ~filter:Losing ?key ()
