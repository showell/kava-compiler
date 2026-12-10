(* Roc's List: a value, never changed in place. A persistent vector, a 32-way
   trie whose last up-to-32 items sit in a tail, so get and append cost
   O(log n) and an old list stays as it was.

   The shape is canonical: every list is built by appends from [empty], and
   the shape after n appends depends on n alone (each array exactly full, none
   empty). So two lists of equal items have equal shapes, and OCaml's
   structural equality cannot be fooled by layout. Roc's [==] on lists is still
   [equal ~eq], since the items' own [is_eq] decides. *)

type 'a node =
  | Branch of 'a node array
  | Leaf of 'a array

type 'a t = {
  count : int;
  shift : int;
  root : 'a node;
  tail : 'a array;
}

let empty = { count = 0; shift = 5; root = Branch [||]; tail = [||] }

let len t = t.count

let is_empty t = t.count = 0

(* The index of the tail's first item. *)
let tail_offset count = if count < 32 then 0 else ((count - 1) lsr 5) lsl 5

let unsafe_get t i =
  let offset = tail_offset t.count in
  if i >= offset then t.tail.(i - offset)
  else
    let rec walk node level =
      match node with
      | Branch kids -> walk kids.((i lsr level) land 31) (level - 5)
      | Leaf items -> items.(i land 31)
    in
    walk t.root t.shift

let rec new_path level node =
  if level = 0 then node else Branch [| new_path (level - 5) node |]

(* The trie below [parent] (at [level]) with a full tail added as the leaf
   after the last; [count] is the list's length before the append. *)
let rec push_tail count level parent tail_node =
  match parent with
  | Leaf _ -> invalid_arg "Rlist.push_tail: a leaf above level 0"
  | Branch kids ->
    let index = ((count - 1) lsr level) land 31 in
    let present = index < Array.length kids in
    let child =
      if level = 5 then tail_node
      else if present then push_tail count (level - 5) kids.(index) tail_node
      else new_path (level - 5) tail_node
    in
    if present then begin
      let copy = Array.copy kids in
      copy.(index) <- child;
      Branch copy
    end
    else Branch (Array.append kids [| child |])

let append t item =
  if t.count - tail_offset t.count < 32 then
    { t with count = t.count + 1; tail = Array.append t.tail [| item |] }
  else
    let tail_node = Leaf t.tail in
    if t.count lsr 5 > 1 lsl t.shift then
      {
        count = t.count + 1;
        shift = t.shift + 5;
        root = Branch [| t.root; new_path t.shift tail_node |];
        tail = [| item |];
      }
    else
      {
        t with
        count = t.count + 1;
        root = push_tail t.count t.shift t.root tail_node;
        tail = [| item |];
      }

(* The items from [start], [n] of them, as a new list; both in range. *)
let range t start n =
  let out = ref empty in
  for i = start to start + n - 1 do
    out := append !out (unsafe_get t i)
  done;
  !out

(* Language support: list literals, iteration in order, and [==]. *)

let of_list items = List.fold_left append empty items

let iter t f =
  for i = 0 to t.count - 1 do
    f (unsafe_get t i)
  done

let equal ~eq a b =
  a.count = b.count
  &&
  let rec from i = i >= a.count || (eq (unsafe_get a i) (unsafe_get b i) && from (i + 1)) in
  from 0

(* The builtins, receiver first, as Roc's method calls give them. *)

let get t i = if i < 0 || i >= t.count then Error `OutOfBounds else Ok (unsafe_get t i)

let first t = if t.count = 0 then Error `ListWasEmpty else Ok (unsafe_get t 0)

let last t = if t.count = 0 then Error `ListWasEmpty else Ok (unsafe_get t (t.count - 1))

let find_first t predicate =
  let rec from i =
    if i >= t.count then Error `NotFound
    else
      let item = unsafe_get t i in
      if predicate item then Ok item else from (i + 1)
  in
  from 0

let any t predicate =
  let rec from i = i < t.count && (predicate (unsafe_get t i) || from (i + 1)) in
  from 0

let contains ~eq t value = any t (fun item -> eq item value)

let starts_with ~eq t prefix =
  prefix.count <= t.count
  &&
  let rec from i = i >= prefix.count || (eq (unsafe_get t i) (unsafe_get prefix i) && from (i + 1)) in
  from 0

(* Clamped at the end: a start past it gives [], a length past it stops there. *)
let sublist t ~start ~len =
  if start >= t.count then empty
  else
    let room = t.count - start in
    range t start (if len > room then room else len)

let drop_first t n = sublist t ~start:n ~len:t.count

let drop_last t n = sublist t ~start:0 ~len:(if t.count <= n then 0 else t.count - n)

let drop_if t predicate =
  let out = ref empty in
  iter t (fun item -> if not (predicate item) then out := append !out item);
  !out

let repeat item n =
  let out = ref empty in
  for _ = 1 to n do
    out := append !out item
  done;
  !out

let concat a b =
  let out = ref a in
  iter b (fun item -> out := append !out item);
  !out

let map t f =
  let out = ref empty in
  iter t (fun item -> out := append !out (f item));
  !out
