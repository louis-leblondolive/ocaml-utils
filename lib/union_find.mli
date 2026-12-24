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



module type S = sig

  type key
  type 'b t

  val create : ?size:int -> unit -> 'b t
  val length : 'b t -> int
  val count : 'b t -> int
  val add : 'b t -> key -> 'b -> unit
  val mem : 'b t -> key -> bool
  val find : 'b t -> key -> key
  val get : 'b t -> key -> 'b
  val set : 'b t -> key -> 'b -> unit
  val try_union : ?merge:('b -> 'b -> 'b) -> 'b t -> key -> key -> bool
  val union : ?merge:('b -> 'b -> 'b) -> 'b t -> key -> key -> unit
  val same : 'b t -> key -> key -> bool
  val size : 'b t -> key -> int
  val classes : 'b t -> ('b * key list) list

end

module Make:
  functor (H: Hashtbl.HashedType) -> S with type key = H.t
