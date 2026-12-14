(* Cut over from the transpiler's output for js/roc/Collector.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type mark = Reached | Unreached

type swept = { cells : Heap.cell Rlist.t; free : Heap.free; live : int }

type waiting = { ids : int Rlist.t; count : int }

let least_threshold : int = 1024

let waiting_with (({ ids = ids; count = count; _ } : waiting) : waiting) (id : int) : waiting =
(if (U64.is_lt (count) ((Rlist.len (ids)))) then (begin
(let evaluated_1 = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 101) *)
(match (Rlist.set (ids) (count) (id)) with Ok value -> value | Error _ -> (Crash.crash "Collector.waiting_with: below the waiting cells' end")) in
let evaluated_2 = (U64.plus (count) (1)) in
({ ids = evaluated_1; count = evaluated_2 } : waiting))
end)
else (begin
({ ids = (Rlist.append (ids) (id)); count = (U64.plus (count) (1)) } : waiting)
end))

let with_value (waiting : waiting) (value : Heap.value) : waiting =
(match value with
| Heap.Reference (id) -> ((waiting_with (waiting) (id)))
| _ -> (waiting))

let with_entries (waiting : waiting) (entries : Heap.entry Rlist.t) : waiting =
begin
let waiting' = (waiting) in
let waiting' = Rlist.fold_left (fun waiting' entry ->
begin
let waiting' = (match (entry : Heap.entry).held with
| Heap.Standing { key = key; value = value; _ } -> ((with_value ((with_value (waiting') (key))) (value)))
| Heap.Gone -> (waiting')) in
waiting'
end) waiting' (entries) in
waiting'
end

let with_ids (waiting : waiting) (ids : int Rlist.t) : waiting =
begin
let waiting' = (waiting) in
let waiting' = Rlist.fold_left (fun waiting' id ->
begin
let waiting' = (waiting_with (waiting') (id)) in
waiting'
end) waiting' (ids) in
waiting'
end

let with_properties (waiting : waiting) (properties : Heap.property Rlist.t) : waiting =
begin
let waiting' = (waiting) in
let waiting' = Rlist.fold_left (fun waiting' property ->
begin
let waiting' = (with_value (waiting') ((property : Heap.property).value)) in
waiting'
end) waiting' (properties) in
waiting'
end

let with_values (waiting : waiting) (values : Heap.value Rlist.t) : waiting =
begin
let waiting' = (waiting) in
let waiting' = Rlist.fold_left (fun waiting' value ->
begin
let waiting' = (with_value (waiting') (value)) in
waiting'
end) waiting' (values) in
waiting'
end

let with_references_of (waiting : waiting) (cell : Heap.cell) : waiting =
(match cell with
| Heap.Object (properties) -> ((with_properties (waiting) (properties)))
| Heap.Instance (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 157) *)
class_, properties) -> (begin
let fields = (with_properties (waiting) (properties)) in
(with_values (fields) ((Rlist.of_list [ Heap.Reference ((class_ : Heap.class_).methods) ])))
end)
| Heap.Builtin (_, properties) -> ((with_properties (waiting) (properties)))
| Heap.Namespace (_, properties) -> ((with_properties (waiting) (properties)))
| Heap.Array (items) -> ((with_values (waiting) (items)))
| Heap.Fun { fun_ = _; scope = scope; _ } -> ((waiting_with (waiting) (scope)))
| Heap.Environment { code = _; boxes = boxes; _ } -> ((with_ids (waiting) (boxes)))
| Heap.Variable (value) -> ((with_value (waiting) (value)))
| (Heap.Map_of (_) | Heap.Set_of (_)) -> ((with_entries (waiting) (((Heap.table_of (cell)) : Heap.table).entries)))
| Heap.Iteration { source = source; view = _; next = _; _ } -> ((waiting_with (waiting) (source)))
| (Heap.Unready_variable | Heap.Timer_handle (_) | Heap.Failure (_, _)) -> (waiting)
| Heap.Freed (_) -> ((Crash.crash "Collector.marked: a live value names a freed cell, so a root was missed")))

let marked (store : Heap_store.t) (roots : int Rlist.t) : mark Rlist.t =
begin
let marks = ref ((Rlist.repeat (Unreached) ((Heap_store.cells_issued store)))) in
let waiting = ref (({ ids = roots; count = (Rlist.len (roots)) } : waiting)) in
while (U64.is_gt ((!waiting).count) (0)) do
begin
let id = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 41) *)
(match (Rlist.get ((!waiting).ids) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 41) *)
(U64.minus ((!waiting).count) (1)))) with Ok value -> value | Error _ -> (Crash.crash "Collector.marked: below the waiting cells' count")) in
waiting := ({ (!waiting) with count = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 42) *)
(U64.minus ((!waiting).count) (1)) } : waiting);
(match (Rlist.get (!marks) (id)) with
| Ok (Unreached) -> (begin
marks := 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 45) *)
(match (Rlist.set (!marks) (id) (Reached)) with Ok value -> value | Error _ -> (Crash.crash "Collector.marked: a mark for every cell"));
waiting := (with_references_of (!waiting) ((Heap_store.cell (store) (id))));
()
end)
| Ok (Reached) -> (())
| Error (Out_of_bounds) -> ((Crash.crash "Collector.marked: a reference names a cell the heap has")))
end
done;
!marks
end

let swept (cells : Heap.cell Rlist.t) (marks : mark Rlist.t) : swept =
begin
let count = (Rlist.len (cells)) in
let cells' = ref (cells) in
let free = ref (Heap.None_free) in
let live = ref (0) in
let at = (count) in
let rec loop_1 at =
(if (U64.is_gt (at) (0)) then (begin
let at = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 65) *)
(U64.minus (at) (1)) in
(match (Rlist.get (marks) (at)) with
| Ok (Reached) -> (begin
live := ((!live) + (1));
()
end)
| Ok (Unreached) -> (begin
cells' := 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 71) *)
(match (Rlist.set (!cells') (at) (Heap.Freed (!free))) with Ok value -> value | Error _ -> (Crash.crash "Collector.swept: inside the cells"));
free := Heap.Free_at (at);
()
end)
| Error (Out_of_bounds) -> ((Crash.crash "Collector.swept: a mark for every cell")));
(loop_1 (at))
end)
else (({ cells = !cells'; free = !free; live = !live } : swept)))
in
loop_1 at
end

let reached_count (marks : mark Rlist.t) : int =
(Rlist.count_if (marks) ((fun mark ->
((mark) = (Reached)))))

let with_value_root (ids : int Rlist.t) (value : Heap.value) : int Rlist.t =
(match value with
| Heap.Reference (id) -> ((Rlist.append (ids) (id)))
| _ -> (ids))
