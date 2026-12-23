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
