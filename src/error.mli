(** The one error every call can return.

    A broker declining an order is {e not} an error: it comes back as a result with [ok = false] and
    the broker's reason in [message]. *)

type code =
  | Bad_request  (** The request is wrong; the message says what to change. *)
  | Unauthorized  (** The key is missing, wrong or revoked. *)
  | Forbidden  (** The key may not do this (a read key trading, for example). *)
  | Not_found
  | Conflict  (** The same call is still running; try again after a pause. *)
  | Plan_limit  (** The team's plan does not allow it. *)
  | Login_failed  (** The broker refused the login. Never retried: fix the password. *)
  | Server_unknown  (** The broker's server name is not known (yet). *)
  | Rate_limited
  | Internal
  | Not_supported  (** This account's platform cannot do it. *)
  | Upstream_failed  (** The broker or the connection to it failed. *)
  | Network  (** OrderFill could not be reached, or the answer could not be read. *)
  | Timeout  (** No answer in time. *)
  | Closed  (** The client was closed. *)
  | Other of string  (** A code this version does not know. *)

type t = {
  code : code;
  message : string;  (** In plain words, ready to show. *)
  status : int;  (** The HTTP status; 0 when the request never got an answer. *)
  details : Yojson.Safe.t option;
  request_id : string option;  (** Quote this to support. *)
}

exception Orderfill_error of t
(** Raised only by [Orderfill.ok_exn]. Every call returns a [result]. *)

val code_to_string : code -> string
(** The code as the API spells it: ["bad_request"], ["login_failed"]… *)

val code_of_string : string -> code

val hint : t -> string option
(** What to do about it, when the server says. *)

val retryable : t -> bool
(** Whether trying again can help. The client already retries these by itself. *)

val to_string : t -> string
(** [code: message (hint)]. *)

val pp : Format.formatter -> t -> unit

(**/**)

val make : ?status:int -> ?details:Yojson.Safe.t -> ?request_id:string -> code -> string -> t
val network : string -> t
val closed : unit -> t
