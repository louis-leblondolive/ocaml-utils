type 'a t = {
  buf : 'a array ;
  dummy : 'a ;
  mutable head : int ;
  mutable tail : int
}

exception Empty

(* Initialization *)
let create ~capacity ~dummy =
  if capacity < 0 then invalid_arg "Ring_buffer.create" ;
  { buf = Array.make (capacity + 1) dummy ;
    dummy = dummy ;
    head = 0 ; tail = 0 }


(* State *)
let size rb = Array.length rb.buf
let next rb i = (i+1) mod size rb
let prev rb i = (i-1 + size rb) mod size rb

let capacity rb = size rb - 1
let length rb = (rb.head - rb.tail + size rb) mod size rb
let is_empty rb = rb.head = rb.tail
let is_full rb = next rb rb.head = rb.tail


(* Write *)
let try_push rb x =
  if is_full rb then false
  else begin
    rb.buf.(rb.head) <- x ;
    rb.head <- next rb rb.head ;
    true
  end

let push_overwrite rb x =
  if is_full rb then rb.tail <- next rb rb.tail ;
  rb.buf.(rb.head) <- x ;
  rb.head <- next rb rb.head


(* Read *)
let pop rb =
  if is_empty rb then raise Empty ;
  let x = rb.buf.(rb.tail) in
  rb.buf.(rb.tail) <- rb.dummy ;
  rb.tail <- next rb rb.tail ;
  x

let pop_opt rb =
  if is_empty rb then None else Some(pop rb)

let peek rb =
  if is_empty rb then raise Empty ;
  rb.buf.(rb.tail)

let peek_opt rb =
  if is_empty rb then None else Some(peek rb)

let peek_newest rb =
  if is_empty rb then raise Empty ;
  rb.buf.(prev rb rb.head)

let peek_newest_opt rb =
  if is_empty rb then None else Some(peek_newest rb)

let drop rb =
  if is_empty rb then raise Empty ;
  rb.buf.(rb.tail) <- rb.dummy ;
  rb.tail <- next rb rb.tail

let get rb n =
  if n < 0 || n >= length rb then invalid_arg "Ring_buffer.get" ;
  rb.buf.( (rb.tail + n) mod size rb )

let get_opt rb n =
  if n < 0 || n >= length rb then None
  else Some(get rb n)


(* Iteration *)
let iter f rb =
  let i = ref rb.tail in
  while !i <> rb.head do
    f rb.buf.(!i) ;
    i := next rb !i
  done

let fold f acc rb =
  let i = ref rb.tail in
  let acc_res = ref acc in
  while !i <> rb.head do
    acc_res := f !acc_res rb.buf.(!i) ;
    i := next rb !i
  done ;
  !acc_res


(* Conversion *)
let to_list rb =
  fold (fun l x -> x :: l) [] rb |> List.rev

let of_list ?capacity ~dummy l =
  let n = List.length l in
  let capacity = Option.value capacity ~default:n in
  if capacity < n then invalid_arg "Ring_buffer.of_list" ;
  let rb = create ~capacity ~dummy in
  List.iter (fun x -> ignore (try_push rb x)) l ;
  rb

let to_seq rb =
  to_list rb |> List.to_seq

let of_seq ?capacity ~dummy s =
  of_list ?capacity ~dummy (List.of_seq s)


(* Utilitaries *)
let clear rb =
  Array.fill rb.buf 0 (size rb) rb.dummy ;
  rb.head <- 0 ;
  rb.tail <- 0
