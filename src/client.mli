(** A client for one API key.

    {[
      Eio_main.run @@ fun env ->
      Eio.Switch.run @@ fun sw ->
      let client = Client.create ~sw ~env ~token:(Sys.getenv "ORDERFILL_API_KEY") () in
      ...
      Client.close client
    ]}

    A client keeps one HTTPS connection open and reuses it, and (after {!connect}) one socket for
    live data and orders. Use a client from the domain that created it. *)

open Types

type t

(** How a connected account sends its trading calls. *)
type transport =
  | Auto
      (** Over the open socket when there is one, REST otherwise or when the socket fails. The
          default. *)
  | Rest  (** Always REST; {!connect} opens no socket. *)

val default_base_url : string

val create :
  sw:Eio.Switch.t ->
  env:
    < clock : [> float Eio.Time.clock_ty ] Eio.Time.clock
    ; net : [> [> `Generic ] Eio.Net.ty ] Eio.Net.t
    ; .. > ->
  token:string ->
  ?base_url:string ->
  ?max_retries:int ->
  ?timeout:float ->
  ?transport:transport ->
  ?stale_after:float ->
  ?stream_url:string ->
  ?stream_options:Stream.options ->
  unit ->
  t
(** [env] is what [Eio_main.run] gives you. [token] is an API key ([of_live_…]).

    - [max_retries] (default 2): extra attempts after [rate_limited], [internal], [upstream_failed]
      and network failures, with backoff. Nothing else is retried.
    - [timeout] (default 90 s): how long one request may take. The first call against an account can
      take 20–40 s while the account logs in.
    - [stale_after] (default 60 s): a tick feed silent this long while the account is ready is
      subscribed again and reported as [Stale]. *)

val close : t -> unit
(** Stop every feed, close the socket and the kept connection, and cancel any pending reconnect.
    Calls after this fail with [Closed]. *)

(** {1 Accounts} *)

val connect :
  t ->
  ?platform:platform ->
  ?transport:Types.transport ->
  ?label:string ->
  ?broker_slug:string ->
  ?broker_name:string ->
  ?chart_symbol:string ->
  ?symbol_map:symbol_map ->
  ?wait:bool ->
  ?timeout:float ->
  ?poll_interval:float ->
  login:string ->
  password:string ->
  server:string ->
  unit ->
  (Connected.t, Error.t) result
(** Connect a trading account and wait until it can trade.

    The same login again is the same account, never a duplicate. A cold start takes 20–40 seconds. A
    refused login fails at once with [Login_failed]; past [timeout] (default 120 s) it fails with
    [Timeout], whose hint repeats the last thing OrderFill said. [~wait:false] returns at once.

    [server] is exactly as MetaTrader spells it, for example ["Exness-MT5Trial9"]. [platform]
    defaults to MT5. *)

val add_account :
  t ->
  ?platform:platform ->
  ?transport:Types.transport ->
  ?label:string ->
  ?broker_slug:string ->
  ?broker_name:string ->
  ?chart_symbol:string ->
  ?symbol_map:symbol_map ->
  login:string ->
  password:string ->
  server:string ->
  unit ->
  (connect_result, Error.t) result
(** Save a trading account without waiting for it to log in. Check [notice] on the result: when set,
    the account was saved but cannot connect yet. *)

val accounts : t -> (account list, Error.t) result

val account : t -> string -> Account.t
(** An account by id. Nothing is fetched until you call something on it. *)

(** {1 Brokers}

    No key needed. *)

module Brokers : sig
  val list : t -> ?q:string -> unit -> (broker list, Error.t) result
  (** Search by brand name. Popular, tested brokers come first. *)

  val servers : t -> string -> (broker_server list, Error.t) result
  (** A broker's servers, by its slug. *)

  val resolve : t -> string -> (broker_match, Error.t) result
  (** Which broker a server name belongs to. *)
end

(** {1 Team and keys} *)

module Team : sig
  val get : t -> (team, Error.t) result
  (** The team, its members, and its plan's limits. *)

  val mine : t -> (team_membership list, Error.t) result
  val invite : t -> ?role:string -> string -> (json, Error.t) result
  val revoke_invite : t -> string -> (unit, Error.t) result
  val accept : t -> string -> (json, Error.t) result
  val set_role : t -> user_id:string -> string -> (unit, Error.t) result
  val remove : t -> string -> (unit, Error.t) result
  val invoices : t -> (invoice list, Error.t) result
end

(** Key management needs a signed-in session: called with an API key these return [Forbidden]. *)
module Keys : sig
  val create : t -> name:string -> key_scope -> (minted_key, Error.t) result
  (** The returned [key] is shown exactly once. Store it before doing anything else. *)

  val list : t -> (api_key list, Error.t) result
  val revoke : t -> string -> (unit, Error.t) result
end

(** {1 Groups}

    TradingView groups (one URL, many accounts) and copy groups (a master, copied to the rest). *)

val groups : t -> (group list, Error.t) result
val group : t -> string -> (group, Error.t) result

val create_group :
  t ->
  ?master_account_id:string ->
  name:string ->
  kind:string ->
  account_ids:string list ->
  unit ->
  (group, Error.t) result
(** [kind] is ["tradingview"] or ["copy"]; a copy group needs [master_account_id]. *)

val update_group :
  t ->
  ?name:string ->
  ?state:string ->
  ?practice:bool ->
  ?copy_existing:bool ->
  string ->
  (group, Error.t) result
(** Rename, pause ([~state:"paused"]), practice mode. What you leave out is unchanged. *)

val delete_group : t -> string -> (unit, Error.t) result
(** The accounts stay connected and open trades stay open. *)

val set_group_account :
  t ->
  ?enabled:bool ->
  ?lots:lots ->
  ?max_daily_loss:float option ->
  group_id:string ->
  string ->
  (group, Error.t) result
(** Add an account to a group, or change it there. [~max_daily_loss:None] clears the limit. *)

val remove_group_account : t -> group_id:string -> string -> (group, Error.t) result

val set_master : t -> group_id:string -> string -> (group, Error.t) result
(** Copy from another account, from now on. *)

val rotate_group_webhook : t -> string -> (group, Error.t) result
(** A TradingView group's new URL. The old one stops working at once. *)

val group_deliveries : t -> string -> (webhook_delivery list, Error.t) result
val copies : t -> string -> (copied_trade list, Error.t) result
val copy_events : t -> string -> (copy_event list, Error.t) result

(** {1 Advanced} *)

val watch :
  t ->
  account_id:string ->
  ?symbol:string ->
  ?interval_ms:int ->
  stream_name ->
  (Stream.subscription, Error.t) result
(** One stream over the client's socket, as raw batches, without {!connect}. *)
