(* The VM's heap: every cell by id, and the free list (heap_store.mli). *)

open Roc

(* An id's slot: a live cell, or a freed one holding the free list's next
   id (the next lowest freed id, None at the list's end). *)
type slot = Live of Heap.cell | Freed of int option

(* slots.(0 .. issued - 1) are the ids issued; past issued is spare
   capacity, never read. free is the free list's head: the lowest freed id,
   None when no id is free. The array is private to this module, so no
   reader can take the capacity for the count, or hold the array across a
   growth that replaces it. *)
type t = { mutable slots : slot array; mutable issued : int; mutable free : int option }

let created () : t = { slots = Array.make 1024 (Freed None); issued = 0; free = None }

let slot_at (store : t) (id : int) (crash_text : Rstr.t) : slot =
  if id < 0 || id >= store.issued then Crash.crash crash_text else store.slots.(id)

let cell (store : t) (id : int) : Heap.cell =
  match slot_at store id "Heap_store.cell: a Ref names a cell the heap has" with
  | Live found -> found
  | Freed _ -> Crash.crash "Heap_store.cell: a live value names a freed cell, so a root was missed"

let cells_issued (store : t) : int = store.issued

(* The free list's next id after a freed cell's. *)
let freed_next (store : t) (id : int) (crash_text : Rstr.t) : int option =
  match slot_at store id crash_text with Freed next -> next | Live _ -> Crash.crash crash_text

let cells_in_use (store : t) : int =
  let rec free_count (at : int option) (count : int) : int =
    match at with
    | None -> count
    | Some id ->
      free_count (freed_next store id "Heap_store.cells_in_use: the free list names only freed cells") (count + 1)
  in
  U64.minus (cells_issued store) (free_count store.free 0)

type placed = { store : t; id : int }

(* The id is bound before any write: issued is the new id only until the
   append moves it. *)
let placed (store : t) (made : Heap.cell) : placed =
  match store.free with
  | None ->
    let id = store.issued in
    if id = Array.length store.slots then begin
      let grown = Array.make (2 * id) (Freed None) in
      Array.blit store.slots 0 grown 0 id;
      store.slots <- grown
    end;
    store.slots.(id) <- Live made;
    store.issued <- id + 1;
    { store; id }
  | Some id ->
    let next = freed_next store id "Heap_store.placed: the free list names only freed cells" in
    store.slots.(id) <- Live made;
    store.free <- next;
    { store; id }

(* The one write of a cell's contents: every writer below goes through it,
   so a Ref naming no live cell crashes here and nowhere else. The slot is
   written in place. *)
let updated (store : t) (id : int) (write : Heap.cell -> Heap.cell) : t =
  (match slot_at store id "Heap_store.updated: a Ref names a cell the heap has" with
   | Live found -> store.slots.(id) <- Live (write found)
   | Freed _ -> Crash.crash "Heap_store.updated: a write to a freed cell, so a value still names it and a root was missed");
  store

let with_property (store : t) (id : int) (key : Rstr.t) (value : Heap.value) : t =
  match slot_at store id "Heap_store.with_property: a Ref names a cell the heap has" with
  | Live (Heap.Object properties | Heap.Instance (_, properties)) -> Heap.Properties.written properties key value; store
  | Live _ -> Crash.crash "Heap_store.with_property: the interpreter writes properties only to objects"
  | Freed _ -> Crash.crash "Heap_store.with_property: a write to a freed cell, so a value still names it and a root was missed"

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

(* Two immutable numbers, so a mark never sees the store's later writes. *)
type allocation_mark = { issued : int; free_head : int option }

let allocation_mark (store : t) : allocation_mark = { issued = cells_issued store; free_head = store.free }

let is_allocated_since (store : t) (mark : allocation_mark) : bool =
  cells_issued store <> mark.issued || store.free <> mark.free_head

let is_free_list_empty (store : t) : bool =
  match store.free with None -> true | Some _ -> false

type swept = { store : t; live : int }

(* From the top id down, each unreached cell is freed (a freed one again
   too, since nothing reaches it), so the free list's head ends as the
   lowest freed id. is_reached must not read the cells, which the walk
   writes as it goes: the collector's marks are made in full first. *)
let swept (store : t) ~(is_reached : int -> bool) : swept =
  let rec walk (at : int) (free : int option) (live : int) : swept =
    if at = 0 then begin
      store.free <- free;
      { store; live }
    end
    else begin
      let at = at - 1 in
      if is_reached at then walk at free (live + 1)
      else begin
        store.slots.(at) <- Freed free;
        walk at (Some at) live
      end
    end
  in
  walk (cells_issued store) None 0
