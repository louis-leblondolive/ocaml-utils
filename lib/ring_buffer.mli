type 'a t

exception Empty
(** Raised by [pop] and [peek] on an empty buffer. *)

(* Initialization *)
val create : capacity:int -> dummy:'a -> 'a t


(* State *)
val capacity : 'a t -> int
val length : 'a t -> int
val is_empty : 'a t -> bool
val is_full : 'a t -> bool


(* Write *)
val try_push : 'a t -> 'a -> bool
val push_overwrite : 'a t -> 'a -> unit


(* Read *)
val pop : 'a t -> 'a
val pop_opt : 'a t -> 'a option

val peek : 'a t -> 'a
val peek_opt : 'a t -> 'a option
val peek_newest : 'a t -> 'a
val peek_newest_opt : 'a t -> 'a option

val drop : 'a t -> unit

val get : 'a t -> int -> 'a
val get_opt : 'a t -> int -> 'a option


(* Iteration *)
val iter : ('a -> unit) -> 'a t -> unit
val fold : ('acc -> 'a -> 'acc) -> 'acc -> 'a t -> 'acc


(* Conversion *)
val to_list : 'a t -> 'a list
val of_list : ?capacity:int -> dummy:'a -> 'a list -> 'a t
val to_seq : 'a t -> 'a Seq.t
val of_seq : ?capacity:int -> dummy:'a -> 'a Seq.t -> 'a t


(* Utilitaries *)
val clear : 'a t -> unit
