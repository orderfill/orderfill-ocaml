type 'a t = {
  sw : Eio.Switch.t;
  queue : 'a Queue.t;
  arrived : Eio.Condition.t;
  latest : bool;  (** Keep only the newest unread item. *)
  mutable ended : bool;
  mutable release : unit -> unit;  (** Give the subscription back. Run once. *)
  mutable on_error : (exn -> unit) list;
}

let buffer_limit = 1_000

let create ~sw ~latest =
  {
    sw;
    queue = Queue.create ();
    arrived = Eio.Condition.create ();
    latest;
    ended = false;
    release = ignore;
    on_error = [];
  }

let push t item =
  if not t.ended then (
    if t.latest then Queue.clear t.queue;
    Queue.push item t.queue;
    if Queue.length t.queue > buffer_limit then ignore (Queue.pop t.queue);
    Eio.Condition.broadcast t.arrived)

(* End the feed without telling the server: it already knows, or the socket is gone. *)
let finish t =
  if not t.ended then (
    t.ended <- true;
    t.release <- ignore;
    Eio.Condition.broadcast t.arrived)

let stop t =
  if not t.ended then (
    let release = t.release in
    finish t;
    release ())

let ended t = t.ended
let set_release t release = t.release <- release

let rec next t =
  match Queue.take_opt t.queue with
  | Some item -> Some item
  | None ->
      if t.ended then None
      else (
        Eio.Condition.await_no_mutex t.arrived;
        next t)

let on_error t handler = t.on_error <- handler :: t.on_error

let on t listener =
  Eio.Fiber.fork_daemon ~sw:t.sw (fun () ->
      let rec loop () =
        match next t with
        | None -> `Stop_daemon
        | Some item ->
            (* A listener that raises must never break the feed. *)
            (try listener item with
            | Eio.Cancel.Cancelled _ as ex -> raise ex
            | ex -> List.iter (fun handler -> try handler ex with _ -> ()) t.on_error);
            loop ()
      in
      loop ())
