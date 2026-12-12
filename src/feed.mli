(** One live feed: prices, positions, orders, fills or balance.

    Read it in a loop, or hand it a listener:
    {[
    let rec loop () =
      match Feed.next ticks with
      | Some tick ->
          Printf.printf "%f %f\n%!" tick.bid tick.ask;
          loop ()
      | None -> () (* the feed was stopped, or ended for good *)
    in
    loop ()
    ]}

    A tick feed keeps only the newest unread tick while you are busy (see {!Connected.ticks}); the
    other feeds never drop anything. Feeds survive a dropped connection: the client reconnects and
    subscribes again by itself. *)

type 'a t

val next : 'a t -> 'a option
(** The next update, waiting for one if need be. [None] once the feed has stopped or ended. *)

val on : 'a t -> ('a -> unit) -> unit
(** Call a listener for every update, in the background. An exception from the listener goes to
    {!on_error} and never breaks the feed. Use either [on] or {!next} on a feed, not both. *)

val on_error : 'a t -> (exn -> unit) -> unit
(** Hear about exceptions raised by listeners. *)

val stop : 'a t -> unit
(** End the feed. A loop over it finishes once what is queued is read. *)

val ended : 'a t -> bool

(**/**)

val create : sw:Eio.Switch.t -> latest:bool -> 'a t
val push : 'a t -> 'a -> unit
val finish : 'a t -> unit
val set_release : 'a t -> (unit -> unit) -> unit
