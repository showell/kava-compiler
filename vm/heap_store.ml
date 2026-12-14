(* The VM's heap: every cell by id, and the free list (heap_store.mli). *)

open Roc

type t = { cells : Heap.cell Rlist.t; free : Heap.free }

let created () : t = { cells = Rlist.empty; free = Heap.None_free }

let cell (store : t) (id : int) : Heap.cell =
  match Rlist.get store.cells id with
  | Ok found -> found
  | Error _ -> Crash.crash "Heap_store.cell: a Ref names a cell the heap has"

let cells_issued (store : t) : int = Rlist.len store.cells

(* The free list's next id after a freed cell's. *)
let freed_next (store : t) (id : int) (crash_text : Rstr.t) : Heap.free =
  match cell store id with Heap.Freed next -> next | _ -> Crash.crash crash_text

let cells_in_use (store : t) : int =
  let rec free_count (at : Heap.free) (count : int) : int =
    match at with
    | Heap.None_free -> count
    | Heap.Free_at id ->
      free_count (freed_next store id "Heap_store.cells_in_use: the free list names only freed cells") (count + 1)
  in
  U64.minus (cells_issued store) (free_count store.free 0)

type placed = { store : t; id : int }

let placed (store : t) (made : Heap.cell) : placed =
  match store.free with
  | Heap.None_free ->
    { store = { cells = Rlist.append store.cells made; free = Heap.None_free }; id = Rlist.len store.cells }
  | Heap.Free_at id ->
    let next = freed_next store id "Heap_store.placed: the free list names only freed cells" in
    (match Rlist.set store.cells id made with
     | Ok cells -> { store = { cells; free = next }; id }
     | Error _ -> Crash.crash "Heap_store.placed: a free cell the heap has")

(* The one write of a cell's contents: every writer below goes through it,
   so a Ref naming no cell crashes here and nowhere else. *)
let updated (store : t) (id : int) (write : Heap.cell -> Heap.cell) : t =
  match Rlist.update store.cells id write with
  | Ok cells -> { store with cells }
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

type allocation_mark = { issued : int; free_head : Heap.free }

let allocation_mark (store : t) : allocation_mark = { issued = cells_issued store; free_head = store.free }

let is_allocated_since (store : t) (mark : allocation_mark) : bool =
  cells_issued store <> mark.issued || store.free <> mark.free_head

let is_free_list_empty (store : t) : bool =
  match store.free with Heap.None_free -> true | Heap.Free_at _ -> false

type swept = { store : t; live : int }

(* From the top id down, each unreached cell is freed (a freed one again
   too, since nothing reaches it), so the free list's head ends as the
   lowest freed id. *)
let swept (store : t) ~(is_reached : int -> bool) : swept =
  let rec walk (at : int) (cells : Heap.cell Rlist.t) (free : Heap.free) (live : int) : swept =
    if at = 0 then { store = { cells; free }; live }
    else begin
      let at = at - 1 in
      if is_reached at then walk at cells free (live + 1)
      else
        match Rlist.set cells at (Heap.Freed free) with
        | Ok cells -> walk at cells (Heap.Free_at at) live
        | Error _ -> Crash.crash "Heap_store.swept: inside the cells"
    end
  in
  walk (cells_issued store) store.cells Heap.None_free 0
