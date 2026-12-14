(* Cut over from the transpiler's output for js/roc/ArrayRules.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type first_place_result = 
(* port-suspect 2 anonymous-union-type: named for the union first_place takes as result (Roc line 32) *)
Place of int | No_place

type flattened_lone_nested = 
(* port-suspect 2 anonymous-union-type: named for the union flattened builds (Roc line 80) *)
Heap.value Rlist.t option

let item_count (store : Heap_store.t) (id : int) : int =
(match (Heap_store.cell (store) (id)) with
| Heap.Array (items) -> ((Heap.Items.count items))
| _ -> ((Crash.crash "ArrayRules.item_count: the interpreter asks only an array for its length")))

let item_at (store : Heap_store.t) (id : int) (position : int) : Heap.value =
(match (Heap_store.cell (store) (id)) with
| Heap.Array (items) -> (Heap.Items.value_at items position)
| _ -> ((Crash.crash "ArrayRules.item_at: the interpreter asks only an array for an item")))

(* An array's own items, not a copy: for a rule that reads a few of them
   and writes nothing before it is done. *)
let items_in (store : Heap_store.t) (id : int) : Heap.Items.t =
(match (Heap_store.cell (store) (id)) with
| Heap.Array (items) -> (items)
| _ -> ((Crash.crash "ArrayRules.items_in: the interpreter asks only an array for its items")))

let first_place (items : Heap.Items.t) (
(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 33) *)
from : int) (test : (Heap.value -> bool)) : first_place_result =
(* From [from] forward, stopping at the first item [test] accepts. *)
let count = Heap.Items.count items in
let rec scan position =
  if position >= count then No_place
  else if test (Heap.Items.value_at items position) then Place position
  else scan (position + 1)
in
scan (max from 0)

let last_place (items : Heap.Items.t) (test : (Heap.value -> bool)) : first_place_result =
(* From the end backward, stopping at the first item [test] accepts. *)
let rec scan position =
  if position < 0 then No_place
  else if test (Heap.Items.value_at items position) then Place position
  else scan (position - 1)
in
scan (Heap.Items.count items - 1)

let place_number (found : first_place_result) : float =
(match found with
| Place (position) -> ((U64.to_f64 (position)))
| No_place -> (-1.0))

(* [out] with [items] flattened [depth] levels appended: each item lands in
   [out] once, however deep it sits. *)
let rec flattened_onto (store : Heap_store.t) (out : Heap.value Rlist.t) (items : Heap.value Rlist.t) (depth : int) : Heap.value Rlist.t =
Rlist.fold_left (fun out item ->
begin
let inner = (match item with
| Heap.Reference (id) when (U64.is_gt (depth) (0)) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Array (nested) -> (Some (Heap.Items.listed nested))
| _ -> (None)))
| _ -> (None)) in
(match inner with
| Some (nested) -> (flattened_onto (store) (out) (nested) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 86) *)
(U64.minus (depth) (1))))
| None -> (Rlist.append (out) (item)))
end) out (items)

let flattened (store : Heap_store.t) (items : Heap.value Rlist.t) (depth : int) : Heap.value Rlist.t =
(flattened_onto (store) (Rlist.empty) (items) (depth))

let numbered_arguments (name : Rstr.t) : int Rlist.t =
(match name with
| ("at" | "flat") -> ((Rlist.of_list [ 0 ]))
| ("slice" | "splice") -> ((Rlist.of_list [ 0; 1 ]))
| ("indexOf" | "includes") -> ((Rlist.of_list [ 1 ]))
| "fill" -> ((Rlist.of_list [ 1; 2 ]))
| _ -> (Rlist.empty))

(* port-suspect 4 long-function: 237 lines (Roc line 108) *)
let rec array_method (machine : Value_rules.machine) (id : int) (name : Rstr.t) (arguments : Builtin_arguments.t) (site : Lexer.source_position) : Value_rules.got =
(match name with
| _ when (not ((Value_rules.is_numbered (arguments) ((numbered_arguments (name)))))) -> (begin
let places = (numbered_arguments (name)) in
(match (Value_rules.numbered_places (arguments) (places)) with
| Some (numbered) -> ((array_method (machine) (id) (name) (numbered) (site)))
| None -> (begin
let why = (Value_rules.unnumbered_why (name) (site)) in
(Value_rules.fault_got (machine) (why))
end))
end)
| "push" -> (begin
let pushed = ({ (machine) with store = (Heap_store.with_items_pushed ((machine : Value_rules.machine).store) (id) ((Builtin_arguments.to_values arguments))) } : Value_rules.machine) in
({ machine = pushed; value = Heap.Number ((U64.to_f64 ((item_count ((pushed : Value_rules.machine).store) (id))))) } : Value_rules.got)
end)
| "pop" -> (begin
let count = (item_count ((machine : Value_rules.machine).store) (id)) in
(if (U64.is_eq (count) (0)) then (begin
({ machine = machine; value = Heap.Undefined } : Value_rules.got)
end)
else (begin
let last = (item_at ((machine : Value_rules.machine).store) (id) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 137) *)
(U64.minus (count) (1)))) in
({ machine = ({ (machine) with store = (Heap_store.with_last_dropped ((machine : Value_rules.machine).store) (id)) } : Value_rules.machine); value = last } : Value_rules.got)
end))
end)
| "join" -> (begin
let separator = (match (Builtin_arguments.at arguments 0) with
| Heap.Text (text) -> (Some ((Text_value.to_string (text))))
| Heap.Undefined -> (Some (","))
| _ -> (None)) in
(match separator with
| Some (text) -> (begin
let parts = ref (Rlist.empty) in
let why' = ref ("") in
Rlist.iter ((Value_rules.items_of ((machine : Value_rules.machine).store) (id))) (fun item ->
begin
let part = (match item with
| Heap.Null -> (Ok (""))
| Heap.Undefined -> (Ok (""))
| _ -> ((Value_rules.text_of ((machine : Value_rules.machine).store) (item)))) in
(match part with
| Ok (phrase) -> (begin
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 163) *)
(Rlist.append (!parts) (phrase));
()
end)
| Error (Run_status.Unsupported (why)) -> (begin
why' := why;
()
end))
end);
(if (Rstr.is_eq (!why') ("")) then (begin
({ machine = machine; value = Heap.Text ((Text_value.of_string ((Rstr.join_with (!parts) (text))))) } : Value_rules.got)
end)
else (begin
(Value_rules.fault_got (machine) (((!why') ^ ((Value_rules.line_note (site))))))
end))
end)
| None -> ((Value_rules.fault_got (machine) (("unsupported: `join` with a separator that is not a string" ^ ((Value_rules.line_note (site))))))))
end)
| "indexOf" -> (begin
let target = 
(Builtin_arguments.at arguments 0) in
let items = (items_in ((machine : Value_rules.machine).store) (id)) in

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 185) *)
let from = (Value_rules.relative_index (
(Builtin_arguments.at arguments 1)) ((Heap.Items.count items)) (0)) in
let found = (first_place (items) (from) ((fun item ->
(Value_rules.is_strictly_equal (item) (target))))) in
({ machine = machine; value = Heap.Number ((place_number (found))) } : Value_rules.got)
end)
| "includes" -> (begin
let target = 
(Builtin_arguments.at arguments 0) in
let items = (items_in ((machine : Value_rules.machine).store) (id)) in

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 192) *)
let from = (Value_rules.relative_index (
(Builtin_arguments.at arguments 1)) ((Heap.Items.count items)) (0)) in
let found = (first_place (items) (from) ((fun item ->
(Value_rules.is_same_value_zero (item) (target))))) in
({ machine = machine; value = Heap.Boolean (((found) <> (No_place))) } : Value_rules.got)
end)
| "lastIndexOf" -> (begin
(if (U64.is_gt ((Builtin_arguments.count arguments)) (1)) then (begin
(Value_rules.fault_got (machine) (("unsupported: `lastIndexOf` from a position" ^ ((Value_rules.line_note (site))))))
end)
else (begin
let target = 
(Builtin_arguments.at arguments 0) in
let items = (items_in ((machine : Value_rules.machine).store) (id)) in
let found = (last_place (items) ((fun item ->
(Value_rules.is_strictly_equal (item) (target))))) in
({ machine = machine; value = Heap.Number ((place_number (found))) } : Value_rules.got)
end))
end)
| "at" -> (begin
let items = (items_in ((machine : Value_rules.machine).store) (id)) in
let found = (match (Value_rules.at_index (
(Builtin_arguments.at arguments 0)) ((Heap.Items.count items))) with
| Ok (position) -> (
Heap.Items.value_at items position)
| Error (Value_rules.Out_of_range) -> (Heap.Undefined)) in
({ machine = machine; value = found } : Value_rules.got)
end)
| "shift" -> (begin
let items = (Value_rules.items_of ((machine : Value_rules.machine).store) (id)) in
(match (Rlist.first (items)) with
| Ok (head) -> (({ machine = ({ (machine) with store = (Heap_store.with_items ((machine : Value_rules.machine).store) (id) ((Rlist.drop_first (items) (1)))) } : Value_rules.machine); value = head } : Value_rules.got))
| Error (List_was_empty) -> (({ machine = machine; value = Heap.Undefined } : Value_rules.got)))
end)
| "unshift" -> (begin
let grown = (Rlist.concat ((Builtin_arguments.to_values arguments)) ((Value_rules.items_of ((machine : Value_rules.machine).store) (id)))) in
let count = (Rlist.len (grown)) in
(let evaluated_1 = ({ (machine) with store = (Heap_store.with_items ((machine : Value_rules.machine).store) (id) (grown)) } : Value_rules.machine) in
let evaluated_2 = Heap.Number ((U64.to_f64 (count))) in
({ machine = evaluated_1; value = evaluated_2 } : Value_rules.got))
end)
| "splice" -> (begin
let items = (Value_rules.items_of ((machine : Value_rules.machine).store) (id)) in
let count = (Rlist.len (items)) in
let start = (Value_rules.relative_index (
(Builtin_arguments.at arguments 0)) (count) (0)) in
let removing = (match (if Builtin_arguments.is_given arguments 1 then Some (Builtin_arguments.at arguments 1) else None) with
| None -> ((if (Builtin_arguments.count arguments = 0) then (begin
0
end)
else (begin

(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 246) *)
(U64.minus (count) (start))
end)))
| Some (Heap.Number (wanted)) -> (begin
(if (((F64.is_nan (wanted))) || ((F64.is_lte (wanted) (0.0)))) then (begin
0
end)
else ((if (F64.is_gte (wanted) ((U64.to_f64 (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 251) *)
(U64.minus (count) (start)))))) then (begin

(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 252) *)
(U64.minus (count) (start))
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 254) *)
(match (F64.to_u64_try ((F64.div_trunc_by (wanted) (1.0)))) with Ok value -> value | Error _ -> 0)
end))))
end)
| Some (_) -> (0)) in
let removed = (Rlist.sublist (items) ~start:(start) ~len:(removing)) in
let kept = (let evaluated_1 = (let evaluated_1 = (Rlist.sublist (items) ~start:(0) ~len:(start)) in
let evaluated_2 = (Builtin_arguments.values_from arguments 2) in
(Rlist.concat (evaluated_1) (evaluated_2))) in
let evaluated_2 = (Rlist.drop_first (items) ((U64.plus (start) (removing)))) in
(Rlist.concat (evaluated_1) (evaluated_2))) in
(Value_rules.alloc (({ (machine) with store = (Heap_store.with_items ((machine : Value_rules.machine).store) (id) (kept)) } : Value_rules.machine)) (Heap.array_of (removed)))
end)
| "fill" -> (begin
let items = (Value_rules.items_of ((machine : Value_rules.machine).store) (id)) in
let count = (Rlist.len (items)) in
let value = 
(Builtin_arguments.at arguments 0) in

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 270) *)
let from = (Value_rules.relative_index (
(Builtin_arguments.at arguments 1)) (count) (0)) in

(* port-suspect 1 keyword-rename: to is an OCaml keyword (Roc line 271) *)

(* port-suspect 1 bare-preposition-name: to_ is a preposition alone (Roc line 271) *)
let to_ = (Value_rules.relative_index (
(Builtin_arguments.at arguments 2)) (count) (count)) in
let filled = (Rlist.map_with_index (items) ((fun item position ->
(if (((U64.is_gte (position) (from))) && ((U64.is_lt (position) (to_)))) then (begin
value
end)
else (begin
item
end))))) in
({ machine = ({ (machine) with store = (Heap_store.with_items ((machine : Value_rules.machine).store) (id) (filled)) } : Value_rules.machine); value = Heap.Reference (id) } : Value_rules.got)
end)
| "flat" -> (begin
let depth = (match (Builtin_arguments.at arguments 0) with
| Heap.Number (levels) when (F64.is_gte (levels) (1.0)) -> ((if (((F64.is_infinite (levels))) || ((F64.is_gt (levels) (1000.0)))) then (begin
1000
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 290) *)
(match (F64.to_u64_try ((F64.div_trunc_by (levels) (1.0)))) with Ok value -> value | Error _ -> 0)
end)))
| Heap.Number (_) -> (0)
| _ -> (1)) in
(Value_rules.alloc (machine) (Heap.array_of ((flattened ((machine : Value_rules.machine).store) ((Value_rules.items_of ((machine : Value_rules.machine).store) (id))) (depth)))))
end)
| "slice" -> (begin
let items = (items_in ((machine : Value_rules.machine).store) (id)) in
let count = (Heap.Items.count items) in

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 300) *)
let from = (Value_rules.relative_index (
(Builtin_arguments.at arguments 0)) (count) (0)) in

(* port-suspect 1 keyword-rename: to is an OCaml keyword (Roc line 301) *)

(* port-suspect 1 bare-preposition-name: to_ is a preposition alone (Roc line 301) *)
let to_ = (Value_rules.relative_index (
(Builtin_arguments.at arguments 1)) (count) (count)) in
let cut = (if (U64.is_gt (to_) (from)) then (begin
(Heap.Items.listed_range (items) ~start:(from) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 303) *)
(U64.minus (to_) (from))))
end)
else (begin
Rlist.empty
end)) in
(Value_rules.alloc (machine) (Heap.array_of (cut)))
end)
| "concat" -> (begin
let out = ((Value_rules.items_of ((machine : Value_rules.machine).store) (id))) in
let out = Rlist.fold_left (fun out argument ->
begin
let out = (match argument with
| Heap.Reference (other) -> ((match (Heap_store.cell ((machine : Value_rules.machine).store) (other)) with
| Heap.Array (more) -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 314) *)
(Rlist.concat (out) (Heap.Items.listed more)))
| _ -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 315) *)
(Rlist.append (out) (argument)))))
| _ -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 317) *)
(Rlist.append (out) (argument)))) in
out
end) out ((Builtin_arguments.to_values arguments)) in
(Value_rules.alloc (machine) (Heap.array_of (out)))
end)
| "reverse" -> (begin
let items = (Value_rules.items_of ((machine : Value_rules.machine).store) (id)) in
let reversed' = (Rlist.empty) in
let k = ((Rlist.len (items))) in
let rec loop_1 k reversed' =
(if (U64.is_gt (k) (0)) then (begin
let reversed' = (Rlist.append (reversed') (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 327) *)
(match (Rlist.get (items) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 327) *)
(U64.minus (k) (1)))) with Ok value -> value | Error _ -> (Crash.crash "ArrayRules.array_method: inside the items")))) in
let k = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 328) *)
(U64.minus (k) (1)) in
(loop_1 (k) (reversed'))
end)
else (let reversed = reversed' in
({ machine = ({ (machine) with store = (Heap_store.with_items ((machine : Value_rules.machine).store) (id) (reversed)) } : Value_rules.machine); value = Heap.Reference (id) } : Value_rules.got)))
in
loop_1 k reversed'
end)
| "keys" -> ((Value_rules.alloc (machine) ((Heap.Iteration { source = id; view = (Heap.Keys : Heap.view); next = 0 }))))
| "values" -> ((Value_rules.alloc (machine) ((Heap.Iteration { source = id; view = (Heap.Values : Heap.view); next = 0 }))))
| "entries" -> ((Value_rules.alloc (machine) ((Heap.Iteration { source = id; view = (Heap.Entries : Heap.view); next = 0 }))))
| ("forEach" | "map" | "filter" | "some" | "every" | "find" | "findIndex" | "flatMap" | "findLast" | "findLastIndex" | "reduce" | "reduceRight" | "sort") -> ((Crash.crash "ArrayRules.array_method: the VM runs the methods that call back itself"))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: the array method `" ^ (name) ^ "`" ^ ((Value_rules.line_note (site))))))))
