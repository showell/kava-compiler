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

(* Roc's Dict.map: each value replaced by [f] of its key and value. *)
let rec map (t : ('k, 'v) t) (f : 'k -> 'v -> 'w) : ('k, 'w) t =
  match t with
  | Empty -> Empty
  | Node n -> Node { left = map n.left f; key = n.key; value = f n.key n.value; right = map n.right f; height = n.height }

(* The smallest entry of a tree that has one, and the tree without it. *)
let rec without_smallest = function
  | Empty -> invalid_arg "Rdict.without_smallest: an empty tree"
  | Node { left = Empty; key; value; right; _ } -> (key, value, right)
  | Node n ->
    let key, value, left = without_smallest n.left in
    (key, value, balanced left n.key n.value n.right)

(* Roc's Dict.remove: the key's entry gone; unchanged when it has none. *)
let rec remove (t : ('k, 'v) t) key =
  match t with
  | Empty -> Empty
  | Node n ->
    let c = compare key n.key in
    if c < 0 then balanced (remove n.left key) n.key n.value n.right
    else if c > 0 then balanced n.left n.key n.value (remove n.right key)
    else
      match n.right with
      | Empty -> n.left
      | right ->
        let k, v, rest = without_smallest right in
        balanced n.left k v rest
