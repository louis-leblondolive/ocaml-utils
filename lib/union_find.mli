type t

val create : int -> t
(** [create n] creates [n] elements [0 ... n-1], each in their own class.
  @raise Invalid_argument if [n < 0].*)

val length : t -> int
(** Total number of elements. *)

val find : t -> int -> int
(** Representant of the element set. Uses path compression, modifying the structure internally.
  @raise Invalid_argument if the index is out of bounds. *)

val try_union : t -> int -> int -> bool
(** Merge the two element sets. Returns [true] if fusion occured, or [false] if the elements
  were already in the same set.
  @raise Invalid_argument if an index is out of bounds. *)

val union : t -> int -> int -> unit
(** Merge the two element sets.
  @raise Invalid_argument if an index is out of bounds. *)

val same : t -> int -> int -> bool
(** @raise Invalid_argument if an index is out of bounds. *)

val size : t -> int -> int
(** Size of an element set.
  @raise Invalid_argument if index is out of bounds *)

val count : t -> int
(** Current number of disjoint sets.*)
