(** Bounded FIFO queues backed by a circular array.

    A ring buffer stores at most {{!capacity}capacity} elements in an array
    allocated once, at creation. Elements are ordered from the {e oldest}
    (next to be popped) to the {e newest} (last pushed).

    {[
      let rb = Ring_buffer.create ~capacity:2 ~dummy:0 in
      Ring_buffer.push_overwrite rb 1;
      Ring_buffer.push_overwrite rb 2;
      Ring_buffer.push_overwrite rb 3;
      assert (Ring_buffer.to_list rb = [ 2; 3 ])
    ]}

    This module is {b not} thread-safe: concurrent accesses from several
    threads or domains must be synchronised by the caller. *)

type 'a t
(** A mutable ring buffer holding elements of type ['a]. *)

exception Empty
(** Raised by {!pop}, {!peek}, {!peek_newest} and {!drop} on an empty
    buffer. *)

(** {1 Initialization} *)

val create : capacity:int -> dummy:'a -> 'a t
(** [create ~capacity ~dummy] is an empty buffer able to hold [capacity]
    elements. [dummy] fills unused slots; it is never returned as an element.
    A buffer of capacity [0] is allowed and is always both empty and full.

    @raise Invalid_argument if [capacity] is negative or too large. *)

(** {1 State} *)

val capacity : 'a t -> int
(** Maximum number of elements the buffer can hold. *)

val length : 'a t -> int
(** Number of elements currently stored. *)

val is_empty : 'a t -> bool
(** [is_empty rb] is [true] if [rb] holds no element. *)

val is_full : 'a t -> bool
(** [is_full rb] is [true] if [length rb = capacity rb]. *)

(** {1 Writing} *)

val try_push : 'a t -> 'a -> bool
(** [try_push rb x] adds [x] as the newest element and returns [true].
    If [rb] is full, it returns [false] and leaves [rb] unchanged. *)

val push_overwrite : 'a t -> 'a -> unit
(** [push_overwrite rb x] adds [x] as the newest element, discarding the
    oldest one if [rb] is full. On a buffer of capacity [0], [x] is
    discarded.

    A discarded value may stay reachable by the garbage collector until its
    slot is reused. *)

(** {1 Reading} *)

val pop : 'a t -> 'a
(** Removes and returns the oldest element.

    @raise Empty if the buffer is empty. *)

val pop_opt : 'a t -> 'a option
(** Like {!pop}, but returns [None] if the buffer is empty. *)

val peek : 'a t -> 'a
(** Returns the oldest element without removing it.

    @raise Empty if the buffer is empty. *)

val peek_opt : 'a t -> 'a option
(** Like {!peek}, but returns [None] if the buffer is empty. *)

val peek_newest : 'a t -> 'a
(** Returns the newest element without removing it.

    @raise Empty if the buffer is empty. *)

val peek_newest_opt : 'a t -> 'a option
(** Like {!peek_newest}, but returns [None] if the buffer is empty. *)

val drop : 'a t -> unit
(** Removes the oldest element without returning it.

    @raise Empty if the buffer is empty. *)

val get : 'a t -> int -> 'a
(** [get rb n] is the [n]-th element of [rb], where index [0] is the oldest.
    Runs in constant time.

    @raise Invalid_argument if [n < 0] or [n >= length rb]. *)

val get_opt : 'a t -> int -> 'a option
(** Like {!get}, but returns [None] if the index is out of bounds. *)

(** {1 Iteration} *)

val iter : ('a -> unit) -> 'a t -> unit
(** [iter f rb] applies [f] to each element, from oldest to newest.
    The behaviour is unspecified if [f] modifies [rb]. *)

val fold : ('acc -> 'a -> 'acc) -> 'acc -> 'a t -> 'acc
(** [fold f init rb] folds [f] over the elements, from oldest to newest.
    The behaviour is unspecified if [f] modifies [rb]. *)

(** {1 Conversion} *)

val to_list : 'a t -> 'a list
(** Elements of the buffer, oldest first. The buffer is not modified. *)

val of_list : ?capacity:int -> dummy:'a -> 'a list -> 'a t
(** [of_list ?capacity ~dummy l] is a buffer containing the elements of [l],
    the head of [l] being the oldest. [capacity] defaults to
    [List.length l].

    @raise Invalid_argument if [capacity] is smaller than [List.length l]. *)

val to_seq : 'a t -> 'a Seq.t
(** Elements of the buffer, oldest first. The contents are copied when
    [to_seq] is called, so later changes to the buffer do not affect the
    sequence. *)

val of_seq : ?capacity:int -> dummy:'a -> 'a Seq.t -> 'a t
(** Like {!of_list}, for a sequence. The whole sequence is consumed
    immediately, so it must be finite.

    @raise Invalid_argument if [capacity] is smaller than the number of
    elements. *)

(** {1 Utilities} *)

val clear : 'a t -> unit
(** Removes all elements and releases the references to them.
    Runs in time linear in the capacity. *)
