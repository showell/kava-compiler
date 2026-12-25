open Roc

type iterated = { machine : Value_rules.machine; values : Heap.value Rlist.t option }

type step = Yield of Heap.value | Yield_pair of Heap.value * Heap.value | Ended

type stepped = { step : step; 
after : int }

let iteration_of (store : Heap_store.t) (id : int) : Heap.iterator_place =
(match (Heap_store.cell (store) (id)) with
| Heap.Iteration (walk) -> (walk)
| _ -> ((Crash.crash "CollectionRules.iteration_of: the interpreter asks only an iterator where it walks")))

let step_at (store : Heap_store.t) (source : int) (view : Heap.view) (position : int) : stepped =
begin
let cell = (Heap_store.cell (store) (source)) in
(match cell with
| Heap.Array (items) -> (begin
let step = (match (if position < Heap.Items.count items then Some (Heap.Items.value_at items position) else None) with
| Some (item) -> ((match view with
| Heap.Keys -> (Yield (Heap.Number ((U64.to_f64 (position)))))
| Heap.Values -> (Yield (item))
| Heap.Entries -> (Yield_pair (Heap.Number ((U64.to_f64 (position))), item))))
| None -> (Ended)) in
({ step = step; after = (U64.plus (position) (1)) } : stepped)
end)
| _ -> ((Crash.crash "CollectionRules.step_at: a walk's source is an array")))
end

let stepped (machine : Value_rules.machine) (({ source = source; view = view; next = next; _ } : Heap.iterator_place) : Heap.iterator_place) : Value_rules.evaluations =
begin
let machine' = ref (machine) in
let values = ref (Rlist.empty) in
let place = (next) in
let going = ref (true) in
let rec loop_1 place =
(if !going then (begin
let ({ step = step; after = 
after; _ } : stepped) = (step_at ((!machine' : Value_rules.machine).store) (source) (view) (place)) in
let place = after in
(match step with
| Yield (value) -> (begin
values := (Rlist.append (!values) (value));
()
end)
| Yield_pair (key, value) -> (begin
let ({ machine = made; value = pair; _ } : Value_rules.got) = (Value_rules.alloc (!machine') (Heap.array_of ((Rlist.of_list [ key; value ])))) in
machine' := made;
values := (Rlist.append (!values) (pair));
()
end)
| Ended -> (begin
going := false;
()
end));
(loop_1 (place))
end)
else (({ machine = !machine'; values = !values } : Value_rules.evaluations)))
in
loop_1 place
end

let walk_length (store : Heap_store.t) (source : int) : int =
begin
let cell = (Heap_store.cell (store) (source)) in
(match cell with
| Heap.Array (items) -> ((Heap.Items.count items))
| _ -> ((Crash.crash "CollectionRules.walk_length: a walk's source is an array")))
end

let iterated (machine : Value_rules.machine) (subject : Heap.value) : iterated =
(match subject with
| Heap.Reference (id) -> ((match (Value_rules.kind_of ((machine : Value_rules.machine).store) (id)) with
| Value_rules.Array_kind (_) -> (begin
let items = (Value_rules.items_of ((machine : Value_rules.machine).store) (id)) in
({ machine = machine; values = Some (items) } : iterated)
end)
| Value_rules.Iterator_kind -> (begin
let walk = (iteration_of ((machine : Value_rules.machine).store) (id)) in
let ({ machine = 
after; values = values; _ } : Value_rules.evaluations) = (stepped (machine) (walk)) in

let end_ = (walk_length ((after : Value_rules.machine).store) ((walk : Heap.iterator_place).source)) in
({ machine = ({ (after) with store = (Heap_store.with_iterator_at ((after : Value_rules.machine).store) (id) (end_)) } : Value_rules.machine); values = Some (values) } : iterated)
end)
| _ -> (({ machine = machine; values = None } : iterated))))
| Heap.Text (text) -> (({ machine = machine; values = Some ((Rlist.map ((Text_value.characters (text))) ((fun character ->
Heap.Text (character))))) } : iterated))
| _ -> (({ machine = machine; values = None } : iterated)))
