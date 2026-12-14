(* Cut over from the transpiler's output for js/roc/CollectionRules.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type iterated = { machine : Value_rules.machine; values : Heap.value Rlist.t option }

type step = Yield of Heap.value | Yield_pair of Heap.value * Heap.value | Skip | Ended

type stepped = { step : step; 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 66) *)
after : int }

type entry_of_error = 
(* port-suspect 2 anonymous-union-type: named for the union entry_of takes as error (Roc line 222) *)
Not_entry

type entry_of_result = 
(* port-suspect 2 anonymous-record-type: named for the record entry_of takes as result (Roc line 222) *)
Heap.held_standing

type collection_method_argument = 
(* port-suspect 2 anonymous-record-type: named for the record collection_method takes as argument (Roc line 239) *)
{ id : int; collection : Value_rules.collection }

type iterated_not_iterable = 
(* port-suspect 2 anonymous-union-type: named for the union iterated builds (Roc line 44) *)
Not_iterable

let iterated_ok (({ machine = machine; values = values; _ } : Value_rules.evaluations) : Value_rules.evaluations) : iterated =
({ machine = machine; values = Some (values) } : iterated)

let iteration_of (cells : Heap.cell Rlist.t) (id : int) : Heap.iterator_place =
(match (Heap.cell_at (cells) (id)) with
| Heap.Iteration (walk) -> (walk)
| _ -> ((Crash.crash "CollectionRules.iteration_of: the interpreter asks only an iterator where it walks")))

let entry_step (cell : Heap.cell) (view : Heap.view) (key : Heap.value) (value : Heap.value) : step =
(match cell with
| Heap.Set_of (_) -> ((match view with
| Heap.Entries -> (Yield_pair (key, key))
| _ -> (Yield (key))))
| _ -> ((match view with
| Heap.Keys -> (Yield (key))
| Heap.Values -> (Yield (value))
| Heap.Entries -> (Yield_pair (key, value)))))

let step_at (cells : Heap.cell Rlist.t) (source : int) (view : Heap.view) (position : int) : stepped =
begin
let cell = (Heap.cell_at (cells) (source)) in
(match cell with
| Heap.Array (items) -> (begin
let step = (match (Rlist.get (items) (position)) with
| Ok (item) -> ((match view with
| Heap.Keys -> (Yield (Heap.Number ((U64.to_f64 (position)))))
| Heap.Values -> (Yield (item))
| Heap.Entries -> (Yield_pair (Heap.Number ((U64.to_f64 (position))), item))))
| Error (Out_of_bounds) -> (Ended)) in
({ step = step; after = (U64.plus (position) (1)) } : stepped)
end)
| (Heap.Map_of (_) | Heap.Set_of (_)) -> ((match (Heap.entry_from ((Heap.table_of (cell))) (position)) with
| Heap.Met { ordinal = ordinal; held = held; _ } -> (begin
let step = (match held with
| Heap.Standing { key = key; value = value; _ } -> ((entry_step (cell) (view) (key) (value)))
| Heap.Gone -> (Skip)) in
({ step = step; after = (U64.plus (ordinal) (1)) } : stepped)
end)
| Heap.None_left -> (({ step = Ended; after = position } : stepped))))
| _ -> ((Crash.crash "CollectionRules.step_at: a walk's source is an array, a Map or a Set")))
end

(* port-suspect 2 record-as-named-arguments: 3 callers, not all literals; reads every field; suggested: stepped machine ~source ~view ~next (Roc line 139) *)
let stepped (machine : Value_rules.machine) (({ source = source; view = view; next = next; _ } : Heap.iterator_place) : Heap.iterator_place) : Value_rules.evaluations =
begin
let machine' = ref (machine) in
let values = ref (Rlist.empty) in
let place = (next) in
let going = ref (true) in
let rec loop_1 place =
(if !going then (begin
let ({ step = step; after = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 145) *)
after; _ } : stepped) = (step_at ((!machine' : Value_rules.machine).cells) (source) (view) (place)) in
let place = after in
(match step with
| Yield (value) -> (begin
values := (Rlist.append (!values) (value));
()
end)
| Yield_pair (key, value) -> (begin
let ({ machine = made; value = pair; _ } : Value_rules.got) = (Value_rules.alloc (!machine') (Heap.Array ((Rlist.of_list [ key; value ])))) in
machine' := made;
values := (Rlist.append (!values) (pair));
()
end)
| Skip -> (())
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

let walk_length (cells : Heap.cell Rlist.t) (source : int) : int =
begin
let cell = (Heap.cell_at (cells) (source)) in
(match cell with
| Heap.Array (items) -> ((Rlist.len (items)))
| _ -> (((Heap.table_of (cell)) : Heap.table).next_ordinal))
end

let iterated (machine : Value_rules.machine) (subject : Heap.value) : iterated =
(match subject with
| Heap.Reference (id) -> ((match (Value_rules.kind_of ((machine : Value_rules.machine).cells) (id)) with
| Value_rules.Array_kind (_) -> (begin
let items = (Value_rules.items_of ((machine : Value_rules.machine).cells) (id)) in
({ machine = machine; values = Some (items) } : iterated)
end)
| Value_rules.Map_kind -> ((iterated_ok ((stepped (machine) (({ source = id; view = (Heap.Entries : Heap.view); next = 0 } : Heap.iterator_place))))))
| Value_rules.Set_kind -> ((iterated_ok ((stepped (machine) (({ source = id; view = (Heap.Values : Heap.view); next = 0 } : Heap.iterator_place))))))
| Value_rules.Iterator_kind -> (begin
let walk = (iteration_of ((machine : Value_rules.machine).cells) (id)) in
let ({ machine = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 37) *)
after; values = values; _ } : Value_rules.evaluations) = (stepped (machine) (walk)) in

(* port-suspect 1 keyword-rename: end is an OCaml keyword (Roc line 38) *)
let end_ = (walk_length ((after : Value_rules.machine).cells) ((walk : Heap.iterator_place).source)) in
({ machine = ({ (after) with cells = (Heap.with_iterator_at ((after : Value_rules.machine).cells) (id) (end_)) } : Value_rules.machine); values = Some (values) } : iterated)
end)
| _ -> (({ machine = machine; values = None } : iterated))))
| Heap.Text (text) -> (({ machine = machine; values = Some ((Rlist.map ((Value_rules.characters ((Text_value.to_string (text))))) ((fun character ->
Heap.Text ((Text_value.of_string (character))))))) } : iterated))
| _ -> (({ machine = machine; values = None } : iterated)))

let entry_of (cells : Heap.cell Rlist.t) (subject : Heap.value) : entry_of_result option =
(match subject with
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Array (items) -> (Some ((let evaluated_1 = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 226) *)
(match (Rlist.get (items) (0)) with Ok value -> value | Error _ -> Heap.Undefined) in
let evaluated_2 = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 226) *)
(match (Rlist.get (items) (1)) with Ok value -> value | Error _ -> Heap.Undefined) in
({ key = evaluated_1; value = evaluated_2 } : Heap.held_standing))))
| (Heap.Object (properties) | Heap.Instance (_, properties)) -> (Some (({ key = (Heap.property_value (properties) ("0")); value = (Heap.property_value (properties) ("1")) } : Heap.held_standing)))
| _ -> (Some (({ key = Heap.Undefined; value = Heap.Undefined } : Heap.held_standing)))))
| _ -> (None))

(* port-suspect 4 long-function: 51 lines (Roc line 168) *)

(* port-suspect 3 deep-nesting: blocks 6 deep (Roc line 168) *)
let collection_made (machine : Value_rules.machine) (collection : Value_rules.collection) (arguments : Heap.value Rlist.t) (site : Lexer.source_position) : Value_rules.got =
begin
let ({ machine = made; value = collection_value; _ } : Value_rules.got) = (Value_rules.alloc (machine) ((match collection with
| Value_rules.Is_map -> (Heap.Map_of ((Rlist.of_list [ Heap.empty_table ])))
| Value_rules.Is_set -> (Heap.Set_of ((Rlist.of_list [ Heap.empty_table ])))))) in
let id = (match collection_value with
| Heap.Reference (placed) -> (placed)
| _ -> ((Crash.crash "CollectionRules.collection_made: an allocation answers a reference"))) in
let given = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 180) *)
(match (Rlist.first (arguments)) with Ok value -> value | Error _ -> Heap.Undefined) in
(if (Value_rules.is_nullish (given)) then (begin
({ machine = made; value = collection_value } : Value_rules.got)
end)
else (begin
let ({ machine = walked; values = given_values; _ } : iterated) = (iterated (made) (given)) in
(match given_values with
| None -> (({ machine = (Value_rules.with_not_iterable (walked) (given) (Value_rules.Argument) (site)); value = Heap.Undefined } : Value_rules.got))
| Some (values) -> (begin
let machine' = ref (walked) in
Rlist.iter (values) (fun each ->
begin
(if (Value_rules.is_running (!machine')) then (begin
machine' := (match collection with
| Value_rules.Is_set -> (({ (!machine') with cells = (Heap.with_entry ((!machine' : Value_rules.machine).cells) (id) (each) (each)) } : Value_rules.machine))
| Value_rules.Is_map -> ((match (entry_of ((!machine' : Value_rules.machine).cells) (each)) with
| Some (({ key = key; value = value; _ } : Heap.held_standing)) -> (({ (!machine') with cells = (Heap.with_entry ((!machine' : Value_rules.machine).cells) (id) (key) (value)) } : Value_rules.machine))
| None -> (begin
let shown = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 202) *)
(match (Value_rules.text_of ((!machine' : Value_rules.machine).cells) (each)) with Ok value -> value | Error _ -> (Value_rules.type_of ((!machine' : Value_rules.machine).cells) (each))) in
(Value_rules.with_error (!machine') (Heap.Type_error) (("Iterator value " ^ (shown) ^ " is not an entry object")) (site))
end))));
()
end))
end);
({ machine = !machine'; value = Heap.Reference (id) } : Value_rules.got)
end))
end))
end

(* port-suspect 4 long-function: 49 lines (Roc line 240) *)
let collection_method (machine : Value_rules.machine) (({ id = id; collection = collection; _ } : collection_method_argument) : collection_method_argument) (name : Rstr.t) (arguments : Heap.value Rlist.t) (site : Lexer.source_position) : Value_rules.got =
begin
let key = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 241) *)
(match (Rlist.first (arguments)) with Ok value -> value | Error _ -> Heap.Undefined) in
(match (collection, name) with
| (Value_rules.Is_map, "get") -> (begin
let table = (Heap.table_of ((Heap.cell_at ((machine : Value_rules.machine).cells) (id)))) in
let found = (match (Heap.entry_value (table) (key)) with
| Ok (value) -> (value)
| Error (Heap.Missing) -> (Heap.Undefined)) in
({ machine = machine; value = found } : Value_rules.got)
end)
| (Value_rules.Is_map, "set") -> (begin
let value = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 252) *)
(match (Rlist.get (arguments) (1)) with Ok value -> value | Error _ -> Heap.Undefined) in
({ machine = ({ (machine) with cells = (Heap.with_entry ((machine : Value_rules.machine).cells) (id) (key) (value)) } : Value_rules.machine); value = Heap.Reference (id) } : Value_rules.got)
end)
| (Value_rules.Is_set, "add") -> (({ machine = ({ (machine) with cells = (Heap.with_entry ((machine : Value_rules.machine).cells) (id) (key) (key)) } : Value_rules.machine); value = Heap.Reference (id) } : Value_rules.got))
| (_, "has") -> (begin
let table = (Heap.table_of ((Heap.cell_at ((machine : Value_rules.machine).cells) (id)))) in
({ machine = machine; value = Heap.Boolean ((Rtry.is_ok ((Heap.entry_value (table) (key))))) } : Value_rules.got)
end)
| (_, "delete") -> (begin
let table = (Heap.table_of ((Heap.cell_at ((machine : Value_rules.machine).cells) (id)))) in
let stood = (Rtry.is_ok ((Heap.entry_value (table) (key)))) in
(if stood then (begin
({ machine = ({ (machine) with cells = (Heap.without_entry ((machine : Value_rules.machine).cells) (id) (key)) } : Value_rules.machine); value = Heap.Boolean (true) } : Value_rules.got)
end)
else (begin
({ machine = machine; value = Heap.Boolean (false) } : Value_rules.got)
end))
end)
| (_, "clear") -> (({ machine = ({ (machine) with cells = (Heap.cleared ((machine : Value_rules.machine).cells) (id)) } : Value_rules.machine); value = Heap.Undefined } : Value_rules.got))
| (_, "forEach") -> ((Crash.crash "CollectionRules.collection_method: the VM runs `forEach`"))
| (_, "keys") -> ((Value_rules.alloc (machine) ((Heap.Iteration { source = id; view = (Heap.Keys : Heap.view); next = 0 }))))
| (_, "values") -> ((Value_rules.alloc (machine) ((Heap.Iteration { source = id; view = (Heap.Values : Heap.view); next = 0 }))))
| (_, "entries") -> ((Value_rules.alloc (machine) ((Heap.Iteration { source = id; view = (Heap.Entries : Heap.view); next = 0 }))))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: the " ^ ((Value_rules.collection_name (collection))) ^ " method `" ^ (name) ^ "`" ^ ((Value_rules.line_note (site))))))))
end
