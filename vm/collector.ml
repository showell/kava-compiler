(* Cut over from the transpiler's output for js/roc/Collector.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

(* The ids still to visit: a stack in a growable int array, written in
   place. *)
type waiting = { mutable ids : int array; mutable count : int }

let least_threshold : int = 1024

let waiting_with (waiting : waiting) (id : int) : unit =
  if waiting.count = Array.length waiting.ids then begin
    let grown = Array.make (max 64 (2 * waiting.count)) 0 in
    Array.blit waiting.ids 0 grown 0 waiting.count;
    waiting.ids <- grown
  end;
  waiting.ids.(waiting.count) <- id;
  waiting.count <- waiting.count + 1

let with_value (waiting : waiting) (value : Heap.value) : unit =
  match value with Heap.Reference id -> waiting_with waiting id | _ -> ()

let with_references_of (waiting : waiting) (cell : Heap.cell) : unit =
  let with_properties (properties : Heap.Properties.t) : unit =
    Heap.Properties.fold_values properties () (fun () value -> with_value waiting value)
  in
  match cell with
  | Heap.Object properties | Heap.Builtin (_, properties) | Heap.Namespace (_, properties) -> with_properties properties
  | Heap.Instance (class_, properties) ->
    with_properties properties;
    waiting_with waiting class_.methods
  | Heap.Array items -> Heap.Items.iter items (with_value waiting)
  | Heap.Fun { fun_ = _; scope; _ } -> waiting_with waiting scope
  | Heap.Environment { code = _; boxes; _ } -> Rlist.iter boxes (waiting_with waiting)
  | Heap.Variable value -> with_value waiting value
  | Heap.Map_of _ | Heap.Set_of _ ->
    Rlist.iter (Heap.table_of cell).entries (fun (entry : Heap.entry) ->
      match entry.held with
      | Heap.Standing { key; value; _ } -> with_value waiting key; with_value waiting value
      | Heap.Gone -> ())
  | Heap.Iteration { source; view = _; next = _; _ } -> waiting_with waiting source
  | Heap.Unready_variable | Heap.Timer_handle _ | Heap.Failure (_, _) -> ()

(* One byte a cell issued: 1 when a root reaches it. Made in full before
   anything reads it, so a sweep that writes the cells can't change it. *)
type marks = { reached : Bytes.t }

let marked (store : Heap_store.t) (roots : int Rlist.t) : marks =
  let reached = Bytes.make (Heap_store.cells_issued store) '\000' in
  let waiting = { ids = [||]; count = 0 } in
  Rlist.iter roots (waiting_with waiting);
  while waiting.count > 0 do
    waiting.count <- waiting.count - 1;
    let id = waiting.ids.(waiting.count) in
    if id < 0 || id >= Bytes.length reached then Crash.crash "Collector.marked: a reference names a cell the heap has";
    if Bytes.get reached id = '\000' then begin
      Bytes.set reached id '\001';
      with_references_of waiting (Heap_store.cell store id)
    end
  done;
  { reached }

let is_reached (marks : marks) (id : int) : bool =
  if id < 0 || id >= Bytes.length marks.reached then Crash.crash "Collector.is_reached: a mark for every cell"
  else Bytes.get marks.reached id = '\001'

let reached_count (marks : marks) : int =
  let count = ref 0 in
  Bytes.iter (fun mark -> if mark = '\001' then incr count) marks.reached;
  !count

let with_value_root (ids : int Rlist.t) (value : Heap.value) : int Rlist.t =
(match value with
| Heap.Reference (id) -> ((Rlist.append (ids) (id)))
| _ -> (ids))
