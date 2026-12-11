(* Roc's Set, for items OCaml's [compare] tells apart exactly as Roc's [==]
   does: Strs and whole numbers (the transpiler writes `Set(Str)` and a
   whole number's Set as an Rset, docs/builtins.md). A persistent AVL tree.
   Nothing iterates over a Set yet, so Roc's insertion order is never seen
   here; a Set iterated over needs that order first. *)

type 'a t = Empty | Node of { left : 'a t; item : 'a; right : 'a t; height : int }

let empty : 'a t = Empty

let height = function Empty -> 0 | Node n -> n.height

let node left item right = Node { left; item; right; height = 1 + max (height left) (height right) }

(* [left], [item] and [right] as one tree again, after an insert made one
   side two levels taller than the other. *)
let balanced left item right =
  let hl = height left and hr = height right in
  if hl > hr + 1 then
    match left with
    | Node { left = ll; item = li; right = lr; _ } when height ll >= height lr -> node ll li (node lr item right)
    | Node { left = ll; item = li; right = Node { left = lrl; item = lri; right = lrr; _ }; _ } ->
      node (node ll li lrl) lri (node lrr item right)
    | _ -> node left item right
  else if hr > hl + 1 then
    match right with
    | Node { left = rl; item = ri; right = rr; _ } when height rr >= height rl -> node (node left item rl) ri rr
    | Node { left = Node { left = rll; item = rli; right = rlr; _ }; item = ri; right = rr; _ } ->
      node (node left item rll) rli (node rlr ri rr)
    | _ -> node left item right
  else node left item right

let rec insert (t : 'a t) item =
  match t with
  | Empty -> node Empty item Empty
  | Node n ->
    let c = compare item n.item in
    if c = 0 then t else if c < 0 then balanced (insert n.left item) n.item n.right else balanced n.left n.item (insert n.right item)

let rec contains (t : 'a t) item =
  match t with
  | Empty -> false
  | Node n ->
    let c = compare item n.item in
    c = 0 || contains (if c < 0 then n.left else n.right) item

let from_list items =
  let out = ref Empty in
  Rlist.iter items (fun item -> out := insert !out item);
  !out
