(* Roc's Dict, for keys OCaml's [compare] tells apart exactly as Roc's [==]
   does: Strs, whole numbers, and records of only those (the transpiler
   writes such a Dict as an Rdict, docs/builtins.md; kava's ownership walk
   keys its callees by a `{ scope, index }` Variable). A persistent AVL tree.
   Nothing iterates over a Dict yet, so Roc's insertion order is never seen
   here; a Dict iterated over needs that order first. *)

type ('k, 'v) t = Empty | Node of { left : ('k, 'v) t; key : 'k; value : 'v; right : ('k, 'v) t; height : int }

let empty : ('k, 'v) t = Empty

let height = function Empty -> 0 | Node n -> n.height

let node left key value right = Node { left; key; value; right; height = 1 + max (height left) (height right) }

(* [left], the entry and [right] as one tree again, after an insert made one
   side two levels taller than the other. *)
let balanced left key value right =
  let hl = height left and hr = height right in
  if hl > hr + 1 then
    match left with
    | Node { left = ll; key = lk; value = lv; right = lr; _ } when height ll >= height lr -> node ll lk lv (node lr key value right)
    | Node { left = ll; key = lk; value = lv; right = Node { left = lrl; key = lrk; value = lrv; right = lrr; _ }; _ } ->
      node (node ll lk lv lrl) lrk lrv (node lrr key value right)
    | _ -> node left key value right
  else if hr > hl + 1 then
    match right with
    | Node { left = rl; key = rk; value = rv; right = rr; _ } when height rr >= height rl -> node (node left key value rl) rk rv rr
    | Node { left = Node { left = rll; key = rlk; value = rlv; right = rlr; _ }; key = rk; value = rv; right = rr; _ } ->
      node (node left key value rll) rlk rlv (node rlr rk rv rr)
    | _ -> node left key value right
  else node left key value right

(* The entry added, replacing the key's old value. *)
let rec insert (t : ('k, 'v) t) key value =
  match t with
  | Empty -> node Empty key value Empty
  | Node n ->
    let c = compare key n.key in
    if c = 0 then Node { n with value }
    else if c < 0 then balanced (insert n.left key value) n.key n.value n.right
    else balanced n.left n.key n.value (insert n.right key value)

type get_error = Key_not_found

let rec get (t : ('k, 'v) t) key : ('v, get_error) result =
  match t with
  | Empty -> Error Key_not_found
  | Node n ->
    let c = compare key n.key in
    if c = 0 then Ok n.value else get (if c < 0 then n.left else n.right) key

let contains (t : ('k, 'v) t) key = Result.is_ok (get t key)
