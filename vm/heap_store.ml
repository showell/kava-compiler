(* The VM's heap: every cell by id, and the free list (heap_store.mli). *)

open Roc

(* An id's slot: a live cell, or a freed one holding the free list's next
   id (the next lowest freed id, None at the list's end). *)
type slot = Live of Heap.cell | Freed of int option

(* free is the free list's head: the lowest freed id, None when no id is
   free. *)
type t = { slots : slot Rlist.t; free : int option; generation : int }

let created () : t = { slots = Rlist.empty; free = None; generation = 0 }

let cell (store : t) (id : int) : Heap.cell =
  match Rlist.get store.slots id with
  | Ok (Live found) -> found
  | Ok (Freed _) -> Crash.crash "Heap_store.cell: a live value names a freed cell, so a root was missed"
  | Error _ -> Crash.crash "Heap_store.cell: a Ref names a cell the heap has"

let cells_issued (store : t) : int = Rlist.len store.slots

(* The free list's next id after a freed cell's. *)
let freed_next (store : t) (id : int) (crash_text : Rstr.t) : int option =
  match Rlist.get store.slots id with Ok (Freed next) -> next | Ok (Live _) | Error _ -> Crash.crash crash_text

let cells_in_use (store : t) : int =
  let rec free_count (at : int option) (count : int) : int =
    match at with
    | None -> count
    | Some id ->
      free_count (freed_next store id "Heap_store.cells_in_use: the free list names only freed cells") (count + 1)
  in
  U64.minus (cells_issued store) (free_count store.free 0)

type placed = { store : t; id : int }

let placed (store : t) (made : Heap.cell) : placed =
  match store.free with
  | None ->
    { store = { store with slots = Rlist.append store.slots (Live made); free = None }; id = Rlist.len store.slots }
  | Some id ->
    let next = freed_next store id "Heap_store.placed: the free list names only freed cells" in
    (match Rlist.set store.slots id (Live made) with
     | Ok slots -> { store = { store with slots; free = next }; id }
     | Error _ -> Crash.crash "Heap_store.placed: a free cell the heap has")

(* The one write of a cell's contents: every writer below goes through it,
   so a Ref naming no live cell crashes here and nowhere else. *)
let updated (store : t) (id : int) (write : Heap.cell -> Heap.cell) : t =
  let written (slot : slot) : slot =
    match slot with
    | Live found -> Live (write found)
    | Freed _ -> Crash.crash "Heap_store.updated: a write to a freed cell, so a value still names it and a root was missed"
  in
  match Rlist.update store.slots id written with
  | Ok slots -> { store with slots }
  | Error _ -> Crash.crash "Heap_store.updated: a Ref names a cell the heap has"

let with_property (store : t) (id : int) (key : Rstr.t) (value : Heap.value) : t =
  updated store id (fun written ->
    match written with
    | Heap.Object properties -> Heap.Object (Heap.properties_with properties key value)
    | Heap.Instance (class_, properties) -> Heap.Instance (class_, Heap.properties_with properties key value)
    | _ -> Crash.crash "Heap_store.with_property: the interpreter writes properties only to objects")

let with_item (store : t) (id : int) (position : int) (value : Heap.value) : t =
  updated store id (fun written ->
    match written with
    | Heap.Array items -> Heap.Array (Heap.items_with items position value)
    | _ -> Crash.crash "Heap_store.with_item: the interpreter writes items only to arrays")

let with_items_pushed (store : t) (id : int) (values : Heap.value Rlist.t) : t =
  updated store id (fun written ->
    match written with
    | Heap.Array items -> Heap.Array (Rlist.concat items values)
    | _ -> Crash.crash "Heap_store.with_items_pushed: the interpreter pushes only onto arrays")

let with_last_dropped (store : t) (id : int) : t =
  updated store id (fun written ->
    match written with
    | Heap.Array items -> Heap.Array (Rlist.drop_last items 1)
    | _ -> Crash.crash "Heap_store.with_last_dropped: the interpreter pops only arrays")

let with_items (store : t) (id : int) (values : Heap.value Rlist.t) : t =
  updated store id (fun _ -> Heap.Array values)

let with_entry (store : t) (id : int) (key : Heap.value) (value : Heap.value) : t =
  updated store id (fun written -> Heap.cell_with_table written (fun table -> Heap.table_with table key value))

let without_entry (store : t) (id : int) (key : Heap.value) : t =
  updated store id (fun written -> Heap.cell_with_table written (fun table -> Heap.table_without table key))

let cleared (store : t) (id : int) : t =
  updated store id (fun written ->
    Heap.cell_with_table written (fun table -> { Heap.empty_table with next_ordinal = table.next_ordinal }))

let with_iterator_at (store : t) (id : int) (next : int) : t =
  updated store id (fun written ->
    match written with
    | Heap.Iteration walk -> Heap.Iteration { walk with next }
    | _ -> Crash.crash "Heap_store.with_iterator_at: the interpreter moves only an iterator on")

let with_variable (store : t) (id : int) (value : Heap.value) : t =
  updated store id (fun _ -> Heap.Variable value)

type allocation_mark = { issued : int; free_head : int option }

let allocation_mark (store : t) : allocation_mark = { issued = cells_issued store; free_head = store.free }

let is_allocated_since (store : t) (mark : allocation_mark) : bool =
  cells_issued store <> mark.issued || store.free <> mark.free_head

let is_free_list_empty (store : t) : bool =
  match store.free with None -> true | Some _ -> false

type swept = { store : t; live : int }

(* From the top id down, each unreached cell is freed (a freed one again
   too, since nothing reaches it), so the free list's head ends as the
   lowest freed id. *)
let swept (store : t) ~(is_reached : int -> bool) : swept =
  let rec walk (at : int) (slots : slot Rlist.t) (free : int option) (live : int) : swept =
    if at = 0 then { store = { store with slots; free }; live }
    else begin
      let at = at - 1 in
      if is_reached at then walk at slots free (live + 1)
      else
        match Rlist.set slots at (Freed free) with
        | Ok slots -> walk at slots (Some at) live
        | Error _ -> Crash.crash "Heap_store.swept: inside the cells"
    end
  in
  walk (cells_issued store) store.slots None 0

(* The linearity guard (until the store is mutable, P6, which removes
   it). Each store an operation gives carries a new generation from the
   one counter below; an operation given a store whose generation is not
   the newest store's crashes, naming itself: a store some operation
   already consumed was read or written again. Every exported operation
   below goes through it; the ones above are the unguarded bodies. *)

let generations = ref 0
let newest = ref 0

let current (name : string) (store : t) : unit =
  if store.generation <> !newest then
    Crash.crash
      (Printf.sprintf "Heap_store.%s: a consumed store was used (its generation %d, the newest %d)" name
         store.generation !newest)

let stamped (store : t) : t =
  incr generations;
  let generation = !generations in
  newest := generation;
  { store with generation }

let read_guarded (name : string) (store : t) : t = current name store; store

let created () : t = stamped (created ())
let cell (store : t) (id : int) : Heap.cell = cell (read_guarded "cell" store) id
let cells_issued (store : t) : int = cells_issued (read_guarded "cells_issued" store)
let cells_in_use (store : t) : int = cells_in_use (read_guarded "cells_in_use" store)

let placed (store : t) (made : Heap.cell) : placed =
  let given = placed (read_guarded "placed" store) made in
  { given with store = stamped given.store }

let with_property (store : t) (id : int) (key : Rstr.t) (value : Heap.value) : t =
  stamped (with_property (read_guarded "with_property" store) id key value)
let with_item (store : t) (id : int) (position : int) (value : Heap.value) : t =
  stamped (with_item (read_guarded "with_item" store) id position value)
let with_items_pushed (store : t) (id : int) (values : Heap.value Rlist.t) : t =
  stamped (with_items_pushed (read_guarded "with_items_pushed" store) id values)
let with_last_dropped (store : t) (id : int) : t = stamped (with_last_dropped (read_guarded "with_last_dropped" store) id)
let with_items (store : t) (id : int) (values : Heap.value Rlist.t) : t =
  stamped (with_items (read_guarded "with_items" store) id values)
let with_entry (store : t) (id : int) (key : Heap.value) (value : Heap.value) : t =
  stamped (with_entry (read_guarded "with_entry" store) id key value)
let without_entry (store : t) (id : int) (key : Heap.value) : t = stamped (without_entry (read_guarded "without_entry" store) id key)
let cleared (store : t) (id : int) : t = stamped (cleared (read_guarded "cleared" store) id)
let with_iterator_at (store : t) (id : int) (next : int) : t =
  stamped (with_iterator_at (read_guarded "with_iterator_at" store) id next)
let with_variable (store : t) (id : int) (value : Heap.value) : t =
  stamped (with_variable (read_guarded "with_variable" store) id value)

let allocation_mark (store : t) : allocation_mark = allocation_mark (read_guarded "allocation_mark" store)
let is_allocated_since (store : t) (mark : allocation_mark) : bool =
  is_allocated_since (read_guarded "is_allocated_since" store) mark
let is_free_list_empty (store : t) : bool = is_free_list_empty (read_guarded "is_free_list_empty" store)

let swept (store : t) ~(is_reached : int -> bool) : swept =
  let given = swept (read_guarded "swept" store) ~is_reached in
  { given with store = stamped given.store }
