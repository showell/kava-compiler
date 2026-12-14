(* Roc's List: a value, never changed in place. A persistent vector, a 32-way
   trie whose last up-to-32 items sit in a tail, so get and append cost
   O(log n) and an old list stays as it was.

   The shape is canonical: every list is built by appends from [empty], so
   its shape depends on its length alone. Roc's [==] on lists is [equal ~eq]
   and nothing else: the items' own [is_eq] decides. *)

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

(* The items as an OCaml list, in order: what a match of list patterns
   (`[word, "length"]`) reads, as OCaml's `[word; "length"]`. *)
(* The first [n] items (all of them when there are fewer), as an OCaml
   list: [n] reads, whatever the length. A match of list patterns reads
   one more item than its longest pattern holds (translate.ml's
   match_patterns), never the whole list. *)
let first_items t n = List.init (min n t.count) (fun i -> unsafe_get t i)

let to_list t =
  let rec from i acc = if i < 0 then acc else from (i - 1) (unsafe_get t i :: acc) in
  from (t.count - 1) []

let equal ~eq a b =
  a.count = b.count
  &&
  let rec from i = i >= a.count || (eq (unsafe_get a i) (unsafe_get b i) && from (i + 1)) in
  from 0

(* The builtins, receiver first, as Roc's method calls give them. *)

(* Each failing builtin's error, one ordinary variant per builtin, spelled
   in OCaml's style for Roc's tag. [first] and [last] share Roc's tag ListWasEmpty,
   so their results are annotated to say which type they give. *)
type get_error = Out_of_bounds
type first_error = List_was_empty
type last_error = List_was_empty
type find_first_error = No_match
type set_error = Out_of_bounds

let get t i : (_, get_error) result = if i < 0 || i >= t.count then Error Out_of_bounds else Ok (unsafe_get t i)

(* Roc's List.set: the list with the item at [i] replaced, `Err(OutOfBounds)`
   at or past the end (Builtin.roc's `set`). The path to the item is copied,
   O(log n); the old list stays as it was, and the shape is its length's. *)
let set t i item : (_, set_error) result =
  if i < 0 || i >= t.count then Error Out_of_bounds
  else
    let offset = tail_offset t.count in
    if i >= offset then begin
      let tail = Array.copy t.tail in
      tail.(i - offset) <- item;
      Ok { t with tail }
    end
    else
      let rec walk node level =
        match node with
        | Branch kids ->
          let copy = Array.copy kids in
          let index = (i lsr level) land 31 in
          copy.(index) <- walk kids.(index) (level - 5);
          Branch copy
        | Leaf items ->
          let copy = Array.copy items in
          copy.(i land 31) <- item;
          Leaf copy
      in
      Ok { t with root = walk t.root t.shift }

(* Roc's List.replace: the list with the item at [i] replaced, and the item
   it held, `Err(OutOfBounds)` at or past the end (Builtin.roc's `replace`).
   Roc takes the item out of a list it holds uniquely, so nothing else
   shares it; here the list is persistent, so this is List.set and a read. *)
type 'a replaced = { list : 'a t; prev : 'a }

let replace t i item : (_ replaced, set_error) result =
  match set t i item with
  | Error e -> Error e
  | Ok list -> Ok { list; prev = unsafe_get t i }

let first t : (_, first_error) result = if t.count = 0 then Error List_was_empty else Ok (unsafe_get t 0)

let last t : (_, last_error) result = if t.count = 0 then Error List_was_empty else Ok (unsafe_get t (t.count - 1))

let find_first t predicate : (_, find_first_error) result =
  let rec from i =
    if i >= t.count then Error No_match
    else
      let item = unsafe_get t i in
      if predicate item then Ok item else from (i + 1)
  in
  from 0

let any t predicate =
  let rec from i = i < t.count && (predicate (unsafe_get t i) || from (i + 1)) in
  from 0

(* Roc's List.sort_with: the items ordered by [compare], whose answers are
   a union of Before, Same and After that each module names for itself, so
   the caller says which values are [before] and [same] (anything else is
   After). Stable, as Roc's sort_impl is (Builtin.roc's sort_by: "items with
   equal fields retain their input order"). *)
let sort_with t compare ~before ~same =
  let items = Array.init t.count (unsafe_get t) in
  Array.stable_sort
    (fun a b ->
      let answer = compare a b in
      if answer = before then -1 else if answer = same then 0 else 1)
    items;
  Array.fold_left append empty items

(* Roc stops at the first item the predicate refuses. *)
let all t predicate =
  let rec from i = i >= t.count || (predicate (unsafe_get t i) && from (i + 1)) in
  from 0

let contains ~eq t value = any t (fun item -> eq item value)

(* Roc compares [prefix == take_first(list, ...)]: the prefix's item first. *)
let starts_with ~eq t prefix =
  prefix.count <= t.count
  &&
  let rec from i = i >= prefix.count || (eq (unsafe_get prefix i) (unsafe_get t i) && from (i + 1)) in
  from 0

(* Clamped at the end: a start past it gives [], a length past it stops there. *)
let sublist t ~start ~len =
  if start >= t.count then empty
  else
    let room = t.count - start in
    range t start (if len > room then room else len)

let drop_first t n = sublist t ~start:n ~len:t.count

(* Roc's List.take_first: the first [n] items, or all of them when fewer. *)
let take_first t n = sublist t ~start:0 ~len:n

(* The trie below [node] (at [level]) without its last leaf, or None when
   that leaf was all it held; [count] is the list's length before the pop,
   whose item [count - 2] is the last the trie keeps. Arrays are as long as
   their children, as append leaves them, so the shape stays canonical. *)
let rec pop_tail count level node =
  match node with
  | Leaf _ -> invalid_arg "Rlist.pop_tail: a leaf above level 0"
  | Branch kids ->
    let index = ((count - 2) lsr level) land 31 in
    if level > 5 then
      match pop_tail count (level - 5) kids.(index) with
      | Some child ->
        let copy = Array.sub kids 0 (index + 1) in
        copy.(index) <- child;
        Some (Branch copy)
      | None -> if index = 0 then None else Some (Branch (Array.sub kids 0 index))
    else if index = 0 then None
    else Some (Branch (Array.sub kids 0 index))

(* The leaf holding item [i], which lies in the trie (below the tail). *)
let leaf_at t i =
  let rec walk node level =
    match node with
    | Branch kids -> walk kids.((i lsr level) land 31) (level - 5)
    | Leaf items -> items
  in
  walk t.root t.shift

(* The list without its last item, O(log n) (a persistent vector's pop):
   the tail shrinks, or, at its last item, the trie's last leaf becomes the
   tail; the shape is the one appends to that length give. An empty list
   is refused, by name (drop_last never pops one). *)
let pop t =
  if t.count = 0 then invalid_arg "Rlist.pop: the list is empty"
  else if t.count = 1 then empty
  else if t.count - tail_offset t.count > 1 then { t with count = t.count - 1; tail = Array.sub t.tail 0 (Array.length t.tail - 1) }
  else
    let tail = leaf_at t (t.count - 2) in
    let root = match pop_tail t.count t.shift t.root with Some root -> root | None -> Branch [||] in
    match root with
    | Branch [| only |] when t.shift > 5 -> { count = t.count - 1; shift = t.shift - 5; root = only; tail }
    | _ -> { t with count = t.count - 1; root; tail }

(* The list without its last [n] items: [n] pops when they are fewer than
   the items kept, so a stack's pop costs O(log n), not a copy of the stack;
   otherwise the kept items appended again. *)
let drop_last t n =
  if n <= 0 then t
  else if t.count <= n then empty
  else if n <= t.count - n then begin
    let out = ref t in
    for _ = 1 to n do
      out := pop !out
    done;
    !out
  end
  else sublist t ~start:0 ~len:(t.count - n)

let drop_if t predicate =
  let out = ref empty in
  iter t (fun item -> if not (predicate item) then out := append !out item);
  !out

(* The items the predicate accepts, in order. *)
let keep_if t predicate = drop_if t (fun item -> not (predicate item))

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

(* Roc's List.drop_at: the list without the item at [i]; unchanged when [i]
   is out of bounds (Builtin.roc's `drop_at`, Zig). The items before [i]
   are shared, not copied; those after it are appended. *)
let drop_at t i = if i < 0 || i >= t.count then t else concat (take_first t i) (drop_first t (i + 1))

let map t f =
  let out = ref empty in
  iter t (fun item -> out := append !out (f item));
  !out

(* Roc's walk, left to right: the accumulator through every item. *)
let fold_left f init t =
  let acc = ref init in
  iter t (fun item -> acc := f !acc item);
  !acc

(* An empty list (Builtin.roc's with_capacity: the capacity is room
   reserved, which a persistent vector has no need of). *)
let with_capacity (_capacity : int) = empty

(* How many items the predicate accepts, first to last (Builtin.roc's
   count_if, a U64). *)
let count_if t predicate = fold_left (fun n item -> if predicate item then n + 1 else n) 0 t

(* Not a Roc builtin: the items as an OCaml array, in order, for hand-owned
   code that reads them by index (docs/builtins.md, "Conversions for
   hand-owned code"). *)
let to_array t =
  if t.count = 0 then [||]
  else
    let items = Array.make t.count (unsafe_get t 0) in
    let at = ref 0 in
    iter t (fun item ->
        items.(!at) <- item;
        incr at);
    items

(* Roc's List.join: each list's items, the lists in order (Builtin.roc's `join`). *)
let join lists = fold_left concat empty lists

(* The VM's builtins (docs/builtins.md, the V1+V2 rows). *)

type update_error = Out_of_bounds
type find_first_index_error = No_match

(* Roc's List.update: the item at [i] replaced by [f] of it, `Err(OutOfBounds)`
   at or past the end. *)
let update t i f : (_, update_error) result =
  match get t i with Ok item -> (match set t i (f item) with Ok t -> Ok t | Error Out_of_bounds -> Error Out_of_bounds) | Error Out_of_bounds -> Error Out_of_bounds

(* The index of the first item the predicate accepts, `Err(NotFound)` when none. *)
let find_first_index t predicate : (int, find_first_index_error) result =
  let rec from i = if i >= t.count then Error No_match else if predicate (unsafe_get t i) then Ok i else from (i + 1) in
  from 0

(* Roc's List.fold: the state through every item, first to last. *)
let fold t init f = fold_left f init t

(* Roc's List.map_with_index: [f] of each item and its index. *)
let map_with_index t f =
  let out = ref empty in
  for i = 0 to t.count - 1 do
    out := append !out (f (unsafe_get t i) i)
  done;
  !out

(* Roc's List.join_map: the lists [f] gives for each item, joined in order. *)
let join_map t f = fold_left (fun out item -> concat out (f item)) empty t

(* Roc's List.keep_oks: the Ok values [f] gives, in order. The function's
   Try is a local one with one bare error tag, which the transpiler writes
   as an option (Checked_type.is_local_optional_result), so [f] gives an
   option here; a function with any other error is a result, and fails to
   build against this one, never silently. *)
let keep_oks t f =
  fold_left (fun out item -> match f item with Some value -> append out value | None -> out) empty t

(* Roc's List.sum: the items added from the item type's zero with that
   type's own plus (Builtin.roc's `list.iter().sum()`), so a U8 sum crashes
   past 255 and an I64 sum is signed. The transpiler passes the item's
   number module's `plus` and zero (translate.ml's summed_items). *)
let sum ~plus ~zero t = fold_left plus zero t

(* Roc's List.from_iter: an iterator's items, in order (U64.until's). *)
let from_iter (items : 'a Seq.t) = Seq.fold_left append empty items
