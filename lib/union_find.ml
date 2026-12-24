type t = {
  parents : int array ;
  mutable count : int ;
}


let create size =
  if size < 0 then invalid_arg "Union_find.create" ;
  { parents = Array.make size (-1) ; count = size }


let length uf =
  Array.length uf.parents


let rec find_root parents x =
  let p = parents.(x) in
  if p < 0 then x
  else begin
    let gp = parents.(p) in
    if gp < 0 then p
    else begin
      parents.(x) <- gp ;
      find_root parents gp
    end
  end


let find uf x =
  if x < 0 || x >= length uf then invalid_arg "Union_find.find" ;
  find_root uf.parents x


let try_union uf x1 x2 =
  if x1 < 0 || x1 >= length uf
    || x2 < 0 || x2 >= length uf then invalid_arg "Union_find.try_union" ;

  let r1 = find uf x1 and r2 = find uf x2 in
  if r1 = r2 then false
  else begin
    let p = uf.parents in
    let min_s, max_s = if p.(r1) <= p.(r2) then (r2, r1) else (r1, r2) in
    p.(max_s) <- p.(max_s) + p.(min_s) ;
    p.(min_s) <- max_s ;
    uf.count <- uf.count - 1 ;
    true
  end


let union uf x1 x2 =
  if x1 < 0 || x1 >= length uf
    || x2 < 0 || x2 >= length uf then invalid_arg "Union_find.union" ;

  ignore (try_union uf x1 x2)


let same uf x1 x2 =
  if x1 < 0 || x1 >= length uf
    || x2 < 0 || x2 >= length uf then invalid_arg "Union_find.same" ;

 (find uf x1) = (find uf x2)


let size uf x =
  if x < 0 || x >= length uf then invalid_arg "Union_find.size" ;
  - uf.parents.(find uf x)

let count uf =
  uf.count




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

module Make(H: Hashtbl.HashedType) = struct

  module Tbl = Hashtbl.Make (H)

  type key = H.t
  type 'b t = {
    ids : int Tbl.t
  }

  let create ?(size=16) () = failwith "not implemented"
  let length uf = failwith "not implemented"
  let count uf = failwith "not implemented"
  let add uf x d = failwith "not implemented"
  let mem uf x = failwith "not implemented"
  let find uf x = failwith "not implemented"
  let get uf x = failwith "not implemented"
  let set uf x d = failwith "not implemented"
  let try_union ?(merge = fun d1 d2 -> d1) uf x1 x2 = failwith "not implemented"
  let union ?(merge = fun d1 d2 -> d1) uf x1 x2 = failwith "not implemented"
  let same uf x1 x2 = failwith "not implemented"
  let size uf x = failwith "not implemented"
  let classes uf = failwith "not implemented"

end
