open Core
open Types

type t = Core.t
type transport = Core.trade_transport = Auto | Rest

let default_base_url = "https://api.orderfill.trade/v1"
let req = Http.request
let enc = Http.encode

let create ~sw ~env ~token ?(base_url = default_base_url) ?(max_retries = 2) ?(timeout = 90.)
    ?(transport = Auto) ?(stale_after = 60.) ?stream_url ?(stream_options = Stream.default_options)
    () : t =
  Lazy.force Http.rng;
  let endpoint = Http.parse_url base_url in
  let http_env = Http.env_of ~sw ~net:env#net ~clock:env#clock in
  (* The socket lives next to the API: the base URL with http turned into ws, plus /ws. *)
  let stream_url =
    match stream_url with
    | Some url -> url
    | None ->
        Printf.sprintf "%s://%s%s/ws"
          (if endpoint.tls then "wss" else "ws")
          (Http.host_header endpoint) endpoint.prefix
  in
  {
    env = http_env;
    token;
    pool = Http.pool http_env endpoint;
    max_retries;
    timeout;
    stream_url;
    stream_options;
    stale_after;
    transport;
    stream = None;
    accounts = [];
    closed = false;
  }

let close (t : t) =
  if not t.closed then (
    let accounts = t.accounts in
    t.accounts <- [];
    List.iter stop_feeds accounts;
    t.closed <- true;
    Option.iter Stream.close t.stream;
    t.stream <- None;
    Http.shutdown t.pool)

module Brokers = struct
  let list (t : t) ?q () =
    field t (req "GET" "/brokers" ~query:(params [ ("q", q) ])) "brokers" (items broker_of_yojson)

  let servers (t : t) slug =
    field t
      (req "GET" ("/brokers/" ^ enc slug ^ "/servers"))
      "servers" (items broker_server_of_yojson)

  let resolve (t : t) server =
    whole t
      (req "POST" "/brokers/resolve" ~body:(`Assoc [ ("server", `String server) ]))
      broker_match_of_yojson
end

module Team = struct
  let get (t : t) = whole t (req "GET" "/team") team_of_yojson
  let mine (t : t) = field t (req "GET" "/team/mine") "teams" (items team_membership_of_yojson)

  let invite (t : t) ?(role = "member") email =
    field t
      (req "POST" "/team/invites"
         ~body:(`Assoc [ ("email", `String email); ("role", `String role) ]))
      "invite" Fun.id

  let revoke_invite (t : t) invite_id = unit t (req "DELETE" ("/team/invites/" ^ enc invite_id))

  let accept (t : t) token =
    field t (req "POST" "/team/accept" ~body:(`Assoc [ ("token", `String token) ])) "team" Fun.id

  let set_role (t : t) ~user_id role =
    unit t (req "PUT" ("/team/members/" ^ enc user_id) ~body:(`Assoc [ ("role", `String role) ]))

  let remove (t : t) user_id = unit t (req "DELETE" ("/team/members/" ^ enc user_id))
  let invoices (t : t) = field t (req "GET" "/team/billing") "invoices" (items invoice_of_yojson)
end

module Keys = struct
  let create (t : t) ~name scope =
    field t
      (req "POST" "/keys"
         ~body:(`Assoc [ ("name", `String name); ("scope", yojson_of_key_scope scope) ]))
      "key" minted_key_of_yojson

  let list (t : t) = field t (req "GET" "/keys") "keys" (items api_key_of_yojson)
  let revoke (t : t) key_id = unit t (req "DELETE" ("/keys/" ^ enc key_id))
end

let account_body ~login ~password ~server ?platform ?transport ?label ?broker_slug ?broker_name
    ?chart_symbol ?symbol_map () =
  obj
    [
      ("platform", Option.map yojson_of_platform platform);
      ("login", str (Some login));
      ("password", str (Some password));
      ("server", str (Some server));
      ("transport", Option.map yojson_of_transport transport);
      ("label", str label);
      ("brokerSlug", str broker_slug);
      ("brokerName", str broker_name);
      ("chartSymbol", str chart_symbol);
      ("symbolMap", Option.map yojson_of_symbol_map symbol_map);
    ]

let add_account (t : t) ?platform ?transport ?label ?broker_slug ?broker_name ?chart_symbol
    ?symbol_map ~login ~password ~server () =
  let body =
    account_body ~login ~password ~server ?platform ?transport ?label ?broker_slug ?broker_name
      ?chart_symbol ?symbol_map ()
  in
  whole t (req "POST" "/accounts" ~body) connect_result_of_yojson

let accounts (t : t) = field t (req "GET" "/accounts") "accounts" (items account_of_yojson)

(* An account by id. Nothing is fetched, and its trading calls stay on REST. *)
let account (t : t) id = Account.make t id ~socket:false

let connect (t : t) ?platform ?transport ?label ?broker_slug ?broker_name ?chart_symbol ?symbol_map
    ?(wait = true) ?(timeout = 120.) ?(poll_interval = 2.) ~login ~password ~server () =
  let* added =
    add_account t ?platform ?transport ?label ?broker_slug ?broker_name ?chart_symbol ?symbol_map
      ~login ~password ~server ()
  in
  let connected = Connected.make t added in
  t.accounts <- Connected.core connected :: t.accounts;
  (* Opened now so the first order already has it; a failure just means REST until it is up. *)
  if t.transport = Auto then ignore (socket t);
  if not wait then Ok connected
  else
    let deadline = t.env.now () +. timeout in
    let give_up error =
      forget t (Connected.core connected);
      Error error
    in
    (* [said] is the last thing OrderFill said while we waited, for the timeout's hint. *)
    let rec poll said =
      match Account.health (Connected.handle connected) with
      | Ok health when health.connected -> Ok ()
      | outcome -> (
          let next =
            match outcome with
            | Ok _ -> Ok said
            | Error error ->
                (* Worth waiting for: a session opening elsewhere, a retryable hiccup, or a
                   server still being searched for. A server that could not be found, or one
                   added under the wrong platform, will not get better by waiting. *)
                let searching =
                  error.code = Server_unknown
                  &&
                  match error.details with
                  | Some d -> member "searching" d = `Bool true
                  | None -> false
                in
                if Error.retryable error || error.code = Conflict || searching then
                  Ok (Some error.message)
                else Error error
          in
          match next with
          | Error error -> give_up error
          | Ok said ->
              if t.closed then Error (Error.closed ())
              else
                let left = deadline -. t.env.now () in
                if left <= 0. then
                  let hint =
                    Option.value said
                      ~default:
                        "The account did not report as connected in time. Check its status in the \
                         dashboard."
                  in
                  give_up
                    (Error.make Timeout
                       ~details:
                         (`Assoc
                            [
                              ("accountId", `String (Connected.id connected)); ("hint", `String hint);
                            ])
                       (Printf.sprintf "%s on %s did not connect within %.0f s" login server timeout))
                else (
                  t.env.sleep (Float.min poll_interval left);
                  poll said))
    in
    let* () = poll None in
    (* The login fills in what only the broker knows (an empty label becomes the account's
       name), so hand back the account as it is now. A failed re-read keeps what we have. *)
    (match Account.get (Connected.handle connected) with
    | Ok fresh -> Connected.set_account connected fresh
    | Error _ -> ());
    set_state (Connected.core connected) Ready;
    Ok connected

(* Groups *)

let group_path id = "/groups/" ^ enc id
let groups (t : t) = field t (req "GET" "/groups") "groups" (items group_of_yojson)
let group (t : t) id = field t (req "GET" (group_path id)) "group" group_of_yojson

let create_group (t : t) ?master_account_id ~name ~kind ~account_ids () =
  let body =
    obj
      [
        ("name", str (Some name));
        ("kind", str (Some kind));
        ("accountIds", Some (`List (List.map (fun id -> `String id) account_ids)));
        ("masterAccountId", str master_account_id);
      ]
  in
  field t (req "POST" "/groups" ~body) "group" group_of_yojson

let update_group (t : t) ?name ?state ?practice ?copy_existing id =
  let body =
    obj
      [
        ("name", str name);
        ("state", str state);
        ("practice", bool practice);
        ("copyExisting", bool copy_existing);
      ]
  in
  field t (req "PATCH" (group_path id) ~body) "group" group_of_yojson

let delete_group (t : t) id = unit t (req "DELETE" (group_path id))

let set_group_account (t : t) ?enabled ?lots ?max_daily_loss ~group_id account_id =
  let body =
    obj
      [
        ("enabled", bool enabled);
        ("lots", Option.map yojson_of_lots lots);
        ("maxDailyLoss", Option.map (function Some v -> `Float v | None -> `Null) max_daily_loss);
      ]
  in
  field t
    (req "PUT" (group_path group_id ^ "/accounts/" ^ enc account_id) ~body)
    "group" group_of_yojson

let remove_group_account (t : t) ~group_id account_id =
  field t
    (req "DELETE" (group_path group_id ^ "/accounts/" ^ enc account_id))
    "group" group_of_yojson

let set_master (t : t) ~group_id account_id =
  field t
    (req "PUT"
       (group_path group_id ^ "/master")
       ~body:(`Assoc [ ("accountId", `String account_id) ]))
    "group" group_of_yojson

let rotate_group_webhook (t : t) group_id =
  field t (req "POST" (group_path group_id ^ "/webhook/rotate")) "group" group_of_yojson

let group_deliveries (t : t) group_id =
  field t
    (req "GET" (group_path group_id ^ "/deliveries"))
    "deliveries"
    (items webhook_delivery_of_yojson)

let copies (t : t) group_id =
  field t (req "GET" (group_path group_id ^ "/copies")) "copies" (items copied_trade_of_yojson)

let copy_events (t : t) group_id =
  field t (req "GET" (group_path group_id ^ "/events")) "events" (items copy_event_of_yojson)

(* The advanced watch: one stream over the client's socket, as raw batches. *)
let watch (t : t) ~account_id ?symbol ?interval_ms stream =
  let* socket = socket t in
  Stream.watch socket ~account_id ?symbol ?interval_ms stream
