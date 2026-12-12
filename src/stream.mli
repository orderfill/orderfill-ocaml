(** The socket by itself, for when you want one stream or one call without {!Client.connect}.

    Most programs never need this module: {!Connected.ticks} and {!Connected.val-stream} are the
    usual way to follow an account. *)

type t

type options = {
  idle_timeout : float;
      (** No frame at all for this many seconds (the server sends a heartbeat every 20) means the
          socket is dead: it is closed and opened again. 0 turns this off. Default 60. *)
  call_timeout : float;
      (** A call over the socket fails with [Timeout] after this long. Default 60. *)
  backoff_base : float;  (** Reconnects wait a random time up to this, doubling. Default 0.5. *)
  backoff_cap : float;  (** …up to this. Default 30. *)
}
(** The socket's timings, in seconds. Change them only in tests. *)

val default_options : options
val default_url : string

val open_ :
  ?options:options ->
  sw:Eio.Switch.t ->
  env:
    < clock : [> float Eio.Time.clock_ty ] Eio.Time.clock
    ; net : [> [> `Generic ] Eio.Net.ty ] Eio.Net.t
    ; .. > ->
  token:string ->
  ?url:string ->
  unit ->
  (t, Error.t) result
(** Open the socket and wait until the server accepts the key. The key goes in the first message,
    never in the URL. A rejected key fails with [Unauthorized] and is not retried. *)

val call : t -> string -> Yojson.Safe.t -> (Yojson.Safe.t, Error.t) result
(** Any method the socket exposes, for one round trip. *)

type subscription

val watch :
  t ->
  account_id:string ->
  ?symbol:string ->
  ?interval_ms:int ->
  Types.stream_name ->
  (subscription, Error.t) result
(** Watch one stream on one account. [Ticks] needs a [symbol]. *)

val next : subscription -> Yojson.Safe.t list option
(** The next batch, as JSON; decode it with the matching [Types.x_of_yojson]. [None] once the stream
    has stopped or ended. *)

val stop : subscription -> unit

val close : t -> unit
(** Close the socket and stop reconnecting. *)

(**/**)

type hooks = { socket : bool -> unit; account_state : string -> string -> unit }

type watcher = {
  data : Yojson.Safe.t list -> unit;
  ended : string -> unit;
  restored : unit -> unit;
}

val start : ?options:options -> ?hooks:hooks -> Http.env -> token:string -> url:string -> t
val is_open : t -> bool

val subscribe :
  t ->
  account_id:string ->
  Types.stream_name ->
  Yojson.Safe.t ->
  watcher ->
  (string * int, Error.t) result

val unwatch : t -> string -> int -> unit
val detach : t -> string -> int -> bool
val resubscribe : t -> string -> (unit, Error.t) result
