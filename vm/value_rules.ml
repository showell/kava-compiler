(* Cut over from the transpiler's output for js/roc/ValueRules.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type machine = { store : Heap_store.t; status : Run_status.t }

type got = { machine : machine; value : Heap.value }

type evaluations = { machine : machine; values : Heap.value Rlist.t }

type conversion_kind = Absent | Callable | Not_callable

type conversion_asked = { subject : Heap.value; key : Rstr.t }

type origin = Written of Ast.expression | Argument | Nested

type kind = Object_kind | Array_kind of int | Function_kind | Builtin_kind | Error_kind | Map_kind | Set_kind | Iterator_kind

type collection = Is_map | Is_set

type uncaught_ending_result = 
(* port-suspect 2 anonymous-union-type: named for the union uncaught_ending takes as result (Roc line 68) *)
Uncaught of Rstr.t | Faulted of Rstr.t

type builtin_constructor_error = 
(* port-suspect 2 anonymous-union-type: named for the union builtin_constructor takes as error (Roc line 371) *)
Not_builtin

type numbered_places_error = 
(* port-suspect 2 anonymous-union-type: named for the union numbered_places takes as error (Roc line 508) *)
Unnumbered

type at_index_error = 
(* port-suspect 2 anonymous-union-type: named for the union at_index takes as error (Roc line 569) *)
Out_of_range

type missing_property_argument = 
(* port-suspect 2 anonymous-record-type: named for the record missing_property takes as argument (Roc line 895) *)
{ key : Rstr.t; site : Lexer.source_position }

let max_depth : int = 10000

(* The note naming line [line], " (line N)": its one home. *)
let numbered_line_note (line : int) : Rstr.t = " (line " ^ U64.to_str line ^ ")"

let line_note (site : Lexer.source_position) : Rstr.t = numbered_line_note site.line

(* An instance's property: its own, else its class's method. *)
let instance_property (store : Heap_store.t) (({ class_; properties; key } : Heap.instance_read) : Heap.instance_read) : (Heap.value, Heap.entry_value_error) result =
(match (Heap.found_property (properties) (key)) with
| Some (found) -> (Ok (found))
| None -> ((match (Heap_store.cell (store) ((class_).methods)) with
| Heap.Object (methods) -> ((match (Heap.found_property (methods) (key)) with
| Some (found) -> (Ok (found))
| None -> (Error (Heap.Missing))))
| _ -> ((Crash.crash "Value_rules.instance_property: a class's table is an object")))))

let type_of (store : Heap_store.t) (subject : Heap.value) : Rstr.t =
(match subject with
| Heap.Number (_) -> ("number")
| Heap.Text (_) -> ("string")
| Heap.Boolean (_) -> ("boolean")
| Heap.Null -> ("object")
| Heap.Undefined -> ("undefined")
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Fun (_) -> ("function")
| Heap.Builtin (_, _) -> ("function")
| (Heap.Namespace ("Math", _) | Heap.Namespace ("console", _)) -> ("object")
| Heap.Namespace (_, _) -> ("function")
| _ -> ("object"))))

let conversion_kind (store : Heap_store.t) ~subject:(subject) ~key:(key) : conversion_kind =
begin
let held = (match subject with
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Object (properties) -> ((match (Heap.found_property (properties) (key)) with
| Some (found) -> (Ok (found))
| None -> (Error (Heap.Missing))))
| Heap.Instance (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 328) *)
class_, properties) -> (begin
let read = ({ class_ = class_; properties = properties; key = key } : Heap.instance_read) in
(instance_property (store) (read))
end)
| _ -> (Error (Heap.Missing))))
| _ -> (Error (Heap.Missing))) in
(match held with
| Ok (value) when (Rstr.is_eq ((type_of (store) (value))) ("function")) -> (Callable)
| Ok (_) -> (Not_callable)
| Error (Heap.Missing) -> (Absent))
end

let conversion_unsupported (key : Rstr.t) : Rstr.t =
("unsupported: the property `" ^ (key) ^ "` of an object, which node would call here")

let primitive_unsupported : Rstr.t = (Rstr.concat ("unsupported: an object whose `toString` and `valueOf` give no primitive,") (" where node throws \"TypeError: Cannot convert object to primitive value\""))

(* The deepest an array nests inside arrays that text_of turns into text:
   one past it is refused, not recursed into. *)
let text_nesting_limit : int = 1000

(* The arrays text_of_seen is inside of, outermost to innermost: their ids,
   for a cycle check in O(1), and how many there are. The table is made
   when the first array is met, so turning a number or a text into text
   allocates none. *)
type arrays_open = { mutable ids : (int, unit) Hashtbl.t option; mutable depth : int }

let is_open (seen : arrays_open) (id : int) : bool =
  match seen.ids with Some ids -> Hashtbl.mem ids id | None -> false

let opened (seen : arrays_open) (id : int) : unit =
  match seen.ids with
  | Some ids -> Hashtbl.add ids id ()
  | None ->
    let ids = Hashtbl.create 8 in
    Hashtbl.add ids id ();
    seen.ids <- Some ids

let closed (seen : arrays_open) (id : int) : unit =
  match seen.ids with Some ids -> Hashtbl.remove ids id | None -> ()

(* port-suspect 4 long-function: 49 lines (Roc line 259) *)
let rec text_of_seen (store : Heap_store.t) (subject : Heap.value) (seen : arrays_open) : Rstr.t =
(match subject with
| Heap.Number (number) -> ((Number_text.number_text (number)))
| Heap.Text (text) -> ((Text_value.to_string (text)))
| Heap.Boolean (truth) -> ((if truth then (begin
"true"
end)
else (begin
"false"
end)))
| Heap.Null -> ("null")
| Heap.Undefined -> ("undefined")
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Array (items) -> (begin
(if (is_open seen id) then (begin
(raise (Run_status.Refused (Run_status.Unsupported ("unsupported: turning a circular array into text"))))
end)
else if seen.depth >= text_nesting_limit then (begin
(raise (Run_status.Refused (Run_status.Unsupported ("unsupported: turning an array nested deeper than " ^ string_of_int text_nesting_limit ^ " levels into text"))))
end)
else (begin
opened seen id;
seen.depth <- seen.depth + 1;
let parts = ref (Rlist.empty) in
Heap.Items.iter (items) (fun item ->
begin
let part = (match item with
| Heap.Null -> ("")
| Heap.Undefined -> ("")
| _ -> ((text_of_seen (store) (item) (seen)))) in
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 283) *)
(Rlist.append (!parts) (part));
()
end);
closed seen id;
seen.depth <- seen.depth - 1;
(Rstr.join_with (!parts) (","))
end))
end)
| (Heap.Object (_) | Heap.Instance (_, _)) -> (begin
let shown = (conversion_kind (store) ~subject:(subject) ~key:("toString")) in
let valued = (conversion_kind (store) ~subject:(subject) ~key:("valueOf")) in
let called = (fun key ->
Error (Run_status.Unsupported ((conversion_unsupported (key))))) in
(match (shown, valued) with
| (Absent, _) -> ("[object Object]")
| (Callable, _) -> ((Run_status.or_refused ((called ("toString")))))
| (Not_callable, Callable) -> ((Run_status.or_refused ((called ("valueOf")))))
| (Not_callable, _) -> ((raise (Run_status.Refused (Run_status.Unsupported (primitive_unsupported))))))
end)
| Heap.Map_of (_) -> ("[object Map]")
| Heap.Set_of (_) -> ("[object Set]")
| Heap.Failure (name, "") -> ((Heap.error_name_text (name)))
| Heap.Failure (name, message) -> ((((Heap.error_name_text (name))) ^ ": " ^ (message)))
| _ -> ((raise (Run_status.Refused (Run_status.Unsupported ("unsupported: turning a function or a builtin object into text"))))))))

let text_of (store : Heap_store.t) (subject : Heap.value) : (Rstr.t, Run_status.refusal) result =
(match ((text_of_seen (store) (subject) ({ ids = None; depth = 0 }))) with value -> Ok value | exception Run_status.Refused error -> Error error)

let uncaught_ending (store : Heap_store.t) (value : Heap.value) (place : Run_status.throw_place) : uncaught_ending_result =
begin
let shown = (match value with
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Failure (_, _) -> ((text_of (store) (value)))
| _ -> ((Inspect.line_of (store) ((Rlist.of_list [ value ]))))))
| _ -> ((Inspect.line_of (store) ((Rlist.of_list [ value ]))))) in
(match shown with
| Ok (text) -> (begin
let first = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 79) *)
(match (Rlist.first ((Rstr.split_on (text) ("\n")))) with Ok value -> value | Error _ -> (Crash.crash "ValueRules.uncaught_ending: a split has a first piece")) in
Uncaught (("Uncaught " ^ (first) ^ ((numbered_line_note place.line))))
end)
| Error (Run_status.Unsupported (why)) -> ((Faulted (((why) ^ ", thrown and not caught" ^ ((numbered_line_note place.line)))) : uncaught_ending_result)))
end

let alloc (machine : machine) (cell : Heap.cell) : got =
begin
let made = Heap_store.placed machine.store cell in
({ machine = { machine with store = made.store }; value = Heap.Reference made.id } : got)
end

let is_running (machine : machine) : bool = Run_status.is_running machine.status

let with_fault (machine : machine) (why : Rstr.t) : machine =
  { machine with status = Run_status.faulted machine.status why }

let with_thrown (machine : machine) (value : Heap.value) (site : Lexer.source_position) : machine =
  { machine with status = Run_status.thrown machine.status { value; place = Run_status.throw_place site } }

let fault_got (machine : machine) (why : Rstr.t) : got =
({ machine = (with_fault (machine) (why)); value = Heap.Undefined } : got)

let with_error (machine : machine) (name : Heap.error_name) (message : Rstr.t) (site : Lexer.source_position) : machine =
(if (not ((is_running (machine)))) then (begin
machine
end)
else (begin
let ({ machine = made; value = error; _ } : got) = (alloc (machine) (Heap.Failure (name, message))) in
(with_thrown (made) (error) (site))
end))

let error_got (machine : machine) (name : Heap.error_name) (message : Rstr.t) (site : Lexer.source_position) : got =
({ machine = (with_error (machine) (name) (message) (site)); value = Heap.Undefined } : got)

(* The callee or value as node's messages write it: the spine of names,
   members, indexes and calls, a literal, or `(intermediate value)`; a
   call's arguments and a function's body are never walked. Built in one
   buffer, so a spine of k links costs O(k), not O(k^2). *)
let rec add_source_text (buffer : Buffer.t) (expression : Ast.expression) : unit =
  let add = Buffer.add_string buffer in
  match expression with
  | Ast.Name (name, _, _) -> add name
  | Ast.Member { receiver = object_; key; _ } ->
    add_source_text buffer object_;
    add ".";
    add key
  | Ast.Index { receiver = object_; key; _ } ->
    add_source_text buffer object_;
    add "[";
    add_source_text buffer key;
    add "]"
  | Ast.Call { callee; _ } ->
    add_source_text buffer callee;
    add "(...)"
  | Ast.Optional_member { receiver = object_; key; _ } ->
    add_source_text buffer object_;
    add "?.";
    add key
  | Ast.Optional_index { receiver = object_; key; _ } ->
    add_source_text buffer object_;
    add "?.[";
    add_source_text buffer key;
    add "]"
  | Ast.Optional_call { callee; _ } ->
    add_source_text buffer callee;
    add "?.(...)"
  | Ast.Chain chain -> add_source_text buffer chain
  | Ast.Number (number, _, _) -> add (Number_text.number_text number)
  | Ast.Text text ->
    add "\"";
    add text;
    add "\""
  | Ast.Boolean truth -> add (if truth then "true" else "false")
  | Ast.Null -> add "null"
  | Ast.Undefined -> add "undefined"
  | Ast.Object_lit ([], _) -> add "{}"
  | Ast.Object_lit _ -> add "{(intermediate value)}"
  | Ast.Array_lit (items, _) ->
    add "[";
    List.iteri
      (fun i item ->
        if i > 0 then add ",";
        match item with
        | Ast.Single single -> add_source_text buffer single
        | Ast.Spread (_, _) -> add "(intermediate value)")
      items;
    add "]"
  | _ -> add "(intermediate value)"

let source_text (expression : Ast.expression) : Rstr.t =
  let buffer = Buffer.create 64 in
  add_source_text buffer expression;
  Buffer.contents buffer

let is_truthy (subject : Heap.value) : bool =
(match subject with
| Heap.Number (number) -> ((not ((((F64.is_eq (number) (0.0))) || ((F64.is_nan (number)))))))
| Heap.Text (text) -> ((not ((Text_value.is_empty (text)))))
| Heap.Boolean (truth) -> (truth)
| Heap.Null -> (false)
| Heap.Undefined -> (false)
| Heap.Reference (_) -> (true))

let is_strictly_equal (left : Heap.value) (right : Heap.value) : bool =
(match (left, right) with
| (Heap.Number (x), Heap.Number (y)) -> ((F64.is_eq (x) (y)))
| (Heap.Text (x), Heap.Text (y)) -> ((Text_value.equal (x) (y)))
| (Heap.Boolean (x), Heap.Boolean (y)) -> ((Bool.equal (x) (y)))
| (Heap.Null, Heap.Null) -> (true)
| (Heap.Undefined, Heap.Undefined) -> (true)
| (Heap.Reference (x), Heap.Reference (y)) -> ((U64.is_eq (x) (y)))
| _ -> (false))

let is_same_value_zero (left : Heap.value) (right : Heap.value) : bool =
(match (left, right) with
| (Heap.Number (x), Heap.Number (y)) -> ((((F64.is_eq (x) (y))) || ((((F64.is_nan (x))) && ((F64.is_nan (y)))))))
| _ -> ((is_strictly_equal (left) (right))))

let added_text (store : Heap_store.t) (subject : Heap.value) : (Rstr.t, Run_status.refusal) result =
(if (((conversion_kind (store) ~subject:(subject) ~key:("valueOf"))) = (Callable)) then (begin
Error (Run_status.Unsupported ((conversion_unsupported ("valueOf"))))
end)
else (begin
(text_of (store) (subject))
end))

(* An operand of `+` as a text value: a text is itself, so appending to it
   can write in place (Text_value.appended); anything else is
   [added_text]'s string, with its faults. *)
let added_text_value (store : Heap_store.t) (subject : Heap.value) : (Text_value.t, Run_status.refusal) result =
  match subject with
  | Heap.Text text -> Ok text
  | _ -> Result.map Text_value.of_string (added_text store subject)

let builtin_constructor (store : Heap_store.t) (subject : Heap.value) : Rstr.t option =
(match subject with
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Namespace (name, _) when (Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "Object"; "Array" ])) (name)) -> (Some (name))
| Heap.Builtin (Heap.String_of, _) -> (Some ("String"))
| Heap.Builtin (Heap.Number_of, _) -> (Some ("Number"))
| _ -> (None)))
| _ -> (None))

let key_of (subject : Heap.value) : (Rstr.t, Run_status.refusal) result =
(match subject with
| Heap.Number (number) -> (Ok ((Number_text.number_text (number))))
| Heap.Text (text) -> (Ok ((Text_value.to_string (text))))
| Heap.Boolean (truth) -> (Ok ((if truth then (begin
"true"
end)
else (begin
"false"
end))))
| Heap.Null -> (Ok ("null"))
| Heap.Undefined -> (Ok ("undefined"))
| Heap.Reference (_) -> (Error (Run_status.Unsupported ("unsupported: an object or array as a property key"))))

let index_of (subject : Heap.value) : (int, Inspect.index_of_key_error) result =
(match subject with
| Heap.Number (number) -> (begin
(if (((F64.is_gte (number) (0.0))) && ((((F64.is_lt (number) (4294967295.0))) && ((F64.is_eq ((F64.div_trunc_by (number) (1.0))) (number)))))) then (begin
Ok ((Inspect.position_of_index (number)))
end)
else (begin
Error (Inspect.Not_index)
end))
end)
| Heap.Text (text) -> ((Inspect.index_of_key ((Text_value.to_string (text)))))
| _ -> (Error (Inspect.Not_index)))

(* The ordering a comparison's sign gives: negative Before, positive After. *)
let ordering_of_sign (sign : int) : Inspect.properties_in_key_order_after_before_same =
  if sign < 0 then Inspect.Before else if sign > 0 then Inspect.After else Inspect.Same

let shown_value (store : Heap_store.t) (subject : Heap.value) : Rstr.t =
(match subject with
| Heap.Text (text) -> ((Inspect.escaped_text ((Text_value.to_string (text)))))
| _ -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 451) *)
(match (Inspect.inspect (store) (subject)) with Ok value -> value | Error _ -> (type_of (store) (subject)))))

let is_nullish (subject : Heap.value) : bool =
((((subject) = (Heap.Null))) || (((subject) = (Heap.Undefined))))

let indexed_properties (items : Heap.value Rlist.t) : Heap.property Rlist.t =
(Rlist.map_with_index (items) ((fun item position ->
({ key = (U64.to_str (position)); value = item } : Heap.property))))

let spread_properties (store : Heap_store.t) (subject : Heap.value) : (Heap.property Rlist.t, Run_status.refusal) result =
(match subject with
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Object (properties) -> (Ok ((Inspect.properties_in_key_order (properties))))
| Heap.Array (items) -> (Ok ((indexed_properties (Heap.Items.listed items))))
| Heap.Instance (_, _) -> (Error (Run_status.Unsupported (Inspect.instance_listed)))
| _ -> (Ok (Rlist.empty))))
| Heap.Text (text) -> (begin
(if (Text_value.is_ascii (text)) then (begin
Ok ((indexed_properties ((Rlist.map ((Text_value.characters (text))) ((fun character ->
Heap.Text (character)))))))
end)
else (begin
Error (Run_status.Unsupported ("unsupported: spreading a string with non-ASCII text into an object"))
end))
end)
| _ -> (Ok (Rlist.empty)))

(* A copy of an array's items, O(its count): for a rule that reads them
   all; one that reads a few reads the cell's Heap.Items. *)
let items_of (store : Heap_store.t) (id : int) : Heap.value Rlist.t =
(match (Heap_store.cell (store) (id)) with
| Heap.Array (items) -> (Heap.Items.listed items)
| _ -> ((Crash.crash "ValueRules.items_of: the interpreter asks only an array for its items")))

let is_numbered (arguments : Builtin_arguments.t) (numbered : int Rlist.t) : bool =
(Rlist.all (numbered) ((fun place ->
(match (Builtin_arguments.at arguments place) with
| (Heap.Number (_) | Heap.Undefined) -> (true)
| _ -> (false)))))

let numbered_places (arguments : Builtin_arguments.t) (numbered : int Rlist.t) : Builtin_arguments.t option =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 509) *)
let exception Early_return of Builtin_arguments.t option in
try
begin
let out = ref (Rlist.empty) in
let place = ref (0) in
Rlist.iter (Builtin_arguments.to_values arguments) (fun given ->
begin
let made = (if (Rlist.contains ~eq:U64.is_eq (numbered) (!place)) then (begin
(match given with
| (Heap.Null | Heap.Boolean (false)) -> (Heap.Number (0.0))
| Heap.Boolean (true) -> (Heap.Number (1.0))
| Heap.Text (text) -> ((match (Inspect.index_number_of_key ((Text_value.to_string (text)))) with
| Ok (index) -> (Heap.Number (index))
| Error (_) -> ((raise (Early_return (None))))))
| (Heap.Number (_) | Heap.Undefined) -> (given)
| _ -> ((raise (Early_return (None)))))
end)
else (begin
given
end)) in
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 528) *)
(Rlist.append (!out) (made));
place := ((!place) + (1));
()
end);
Some (Builtin_arguments.of_values !out)
end
with Early_return value -> value

let unnumbered_why (name : Rstr.t) (site : Lexer.source_position) : Rstr.t =
begin
let why = "a string other than an index, or an object, which node would make a number" in
("unsupported: `" ^ (name) ^ "` given " ^ (why) ^ ((line_note (site))))
end

let relative_index (subject : Heap.value) (length : int) (otherwise : int) : int =
(match subject with
| Heap.Number (x) -> (begin
let truncated = (if (F64.is_nan (x)) then (begin
0.0
end)
else (begin
(F64.div_trunc_by (x) (1.0))
end)) in
(if (F64.is_lt (truncated) (0.0)) then (begin
let from_end = (F64.plus ((U64.to_f64 (length))) (truncated)) in
(if (F64.is_lt (from_end) (0.0)) then (begin
0
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 557) *)
(match (F64.to_u64_try (from_end)) with Ok value -> value | Error _ -> 0)
end))
end)
else ((if (F64.is_gte (truncated) ((U64.to_f64 (length)))) then (begin
length
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 562) *)
(match (F64.to_u64_try (truncated)) with Ok value -> value | Error _ -> 0)
end))))
end)
| _ -> (otherwise))

let at_index (subject : Heap.value) (length : int) : (int, at_index_error) result =
begin
let wanted = (match subject with
| Heap.Number (number) when (not ((F64.is_nan (number)))) -> ((F64.div_trunc_by (number) (1.0)))
| _ -> (0.0)) in
let place = (if (F64.is_lt (wanted) (0.0)) then (begin
(F64.plus ((U64.to_f64 (length))) (wanted))
end)
else (begin
wanted
end)) in
(if (((F64.is_gte (place) (0.0))) && ((F64.is_lt (place) ((U64.to_f64 (length)))))) then (begin
(Rtry.map_err ((F64.to_u64_try (place))) ((fun _ ->
Out_of_range)))
end)
else (begin
Error (Out_of_range)
end))
end

let is_callable (store : Heap_store.t) (value : Heap.value) : bool =
(match value with
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Fun (_) -> (true)
| Heap.Builtin (_, _) -> (true)
| _ -> (false)))
| _ -> (false))

let unready_message (name : Rstr.t) : Rstr.t =
("Cannot access '" ^ (name) ^ "' before initialization")

let missing_name_got (machine : machine) (name : Rstr.t) (site : Lexer.source_position) : got =
(if (Node_globals.is_node_global (name)) then (begin
(fault_got (machine) (("unsupported: the builtin `" ^ (name) ^ "`" ^ ((line_note (site))))))
end)
else (begin
(error_got (machine) (Heap.Reference_error) (((name) ^ " is not defined")) (site))
end))

let unary (machine : machine) (operator : Ast.unary_operator) (subject : Heap.value) (site : Lexer.source_position) : got =
(match operator with
| Ast.Not -> (({ machine = machine; value = Heap.Boolean ((not ((is_truthy (subject))))) } : got))
| Ast.Type_of -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((type_of ((machine).store) (subject))))) } : got))
| Ast.Negate -> ((match subject with
| Heap.Number (number) -> (({ machine = machine; value = Heap.Number ((F64.negate (number))) } : got))
| _ -> ((fault_got (machine) ((let evaluated_1 = ((type_of ((machine).store) (subject))) in
let evaluated_2 = ((line_note (site))) in
("unsupported: `-` on a " ^ evaluated_1 ^ " (a coercion)" ^ evaluated_2)))))))
| Ast.Plus -> ((match subject with
| Heap.Number (number) -> (({ machine = machine; value = Heap.Number (number) } : got))
| _ -> ((fault_got (machine) ((let evaluated_1 = ((type_of ((machine).store) (subject))) in
let evaluated_2 = ((line_note (site))) in
("unsupported: `+` on a " ^ evaluated_1 ^ " (a coercion)" ^ evaluated_2)))))))
| Ast.Bit_not -> ((match subject with
| Heap.Number (number) -> (({ machine = machine; value = Heap.Number ((Js_word.bit_not (number))) } : got))
| _ -> (begin
let kind = (type_of ((machine).store) (subject)) in
let note = (line_note (site)) in
(fault_got (machine) (("unsupported: `~` on a " ^ (kind) ^ " (a coercion)" ^ (note))))
end))))

let add (machine : machine) (left : Heap.value) (right : Heap.value) (site : Lexer.source_position) : got =
(match (left, right) with
| (Heap.Number (x), Heap.Number (y)) -> (({ machine = machine; value = Heap.Number ((F64.plus (x) (y))) } : got))
| _ -> (begin
let is_texty = (fun subject ->
(match subject with
| Heap.Text (_) -> (true)
| Heap.Reference (_) -> (true)
| _ -> (false))) in
(if (((is_texty (left))) || ((is_texty (right)))) then (begin
(match (let evaluated_1 = (added_text_value ((machine).store) (left)) in
let evaluated_2 = (added_text_value ((machine).store) (right)) in
(evaluated_1, evaluated_2)) with
| (Ok (x), Ok (y)) -> (({ machine = machine; value = Heap.Text ((Text_value.appended (x) (y))) } : got))
| (Error (Run_status.Unsupported (why)), _) -> ((fault_got (machine) (((why) ^ ((line_note (site)))))))
| (_, Error (Run_status.Unsupported (why))) -> ((fault_got (machine) (((why) ^ ((line_note (site))))))))
end)
else (begin
(fault_got (machine) ((let evaluated_1 = ((type_of ((machine).store) (left))) in
let evaluated_2 = ((type_of ((machine).store) (right))) in
let evaluated_3 = ((line_note (site))) in
("unsupported: `+` on a " ^ evaluated_1 ^ " and a " ^ evaluated_2 ^ " (a coercion)" ^ evaluated_3))))
end))
end))

let power (x : float) (y : float) : float =
(if (((F64.is_nan (y))) || ((((((F64.is_eq (x) (1.0))) || ((F64.is_eq (x) (-1.0))))) && ((F64.is_infinite (y)))))) then (begin
(F64.div_by (0.0) (0.0))
end)
else (begin
(F64.pow (x) (y))
end))

let remainder (x : float) (y : float) : float =
(if (((F64.is_eq (y) (0.0))) || ((((F64.is_nan (x))) || ((((F64.is_nan (y))) || ((F64.is_infinite (x)))))))) then (begin
(F64.div_by (0.0) (0.0))
end)
else ((if (F64.is_infinite (y)) then (begin
x
end)
else (begin
(F64.rem_by (x) (y))
end))))

let arithmetic (operator : Ast.binary_operator) (x : float) (y : float) : Heap.value =
(match operator with
| Ast.Subtract -> (Heap.Number ((F64.minus (x) (y))))
| Ast.Multiply -> (Heap.Number ((F64.times (x) (y))))
| Ast.Divide -> (Heap.Number ((F64.div_by (x) (y))))
| Ast.Remainder -> (Heap.Number ((remainder (x) (y))))
| Ast.Power -> (Heap.Number ((power (x) (y))))
| Ast.Less -> (Heap.Boolean ((F64.is_lt (x) (y))))
| Ast.Less_or_equal -> (Heap.Boolean ((F64.is_lte (x) (y))))
| Ast.Greater -> (Heap.Boolean ((F64.is_gt (x) (y))))
| Ast.Greater_or_equal -> (Heap.Boolean ((F64.is_gte (x) (y))))
| Ast.Add -> (Heap.Number ((F64.plus (x) (y))))
| Ast.Strict_equal -> (Heap.Boolean ((F64.is_eq (x) (y))))
| Ast.Strict_not_equal -> (Heap.Boolean (not (F64.is_eq (x) (y))))
(* The bitwise operators: JavaScript's 32-bit word (vm/js_word.ml). *)
| Ast.Bit_and -> (Heap.Number ((Js_word.bit_and (x) (y))))
| Ast.Bit_or -> (Heap.Number ((Js_word.bit_or (x) (y))))
| Ast.Bit_exclusive_or -> (Heap.Number ((Js_word.bit_xor (x) (y))))
| Ast.Shift_left -> (Heap.Number ((Js_word.shift_left (x) (y))))
| Ast.Shift_right -> (Heap.Number ((Js_word.shift_right (x) (y))))
| Ast.Shift_right_unsigned -> (Heap.Number ((Js_word.shift_right_unsigned (x) (y)))))

(* port-suspect 4 long-function: 44 lines (Roc line 646) *)
let binary (machine : machine) (operator : Ast.binary_operator) (left : Heap.value) (right : Heap.value) (site : Lexer.source_position) : got =
(match operator with
| Ast.Strict_equal -> (({ machine = machine; value = Heap.Boolean ((is_strictly_equal (left) (right))) } : got))
| Ast.Strict_not_equal -> (({ machine = machine; value = Heap.Boolean ((not ((is_strictly_equal (left) (right))))) } : got))
| Ast.Add -> ((add (machine) (left) (right) (site)))
| _ -> ((match (left, right) with
| (Heap.Number (x), Heap.Number (y)) -> (({ machine = machine; value = (arithmetic (operator) (x) (y)) } : got))
| (Heap.Text (x), Heap.Text (y)) -> (let order = (ordering_of_sign ((Text_value.compare_bytes (x) (y)))) in
(match operator with
| Ast.Less -> (({ machine = machine; value = Heap.Boolean (((order) = (Inspect.Before))) } : got))
| Ast.Less_or_equal -> (({ machine = machine; value = Heap.Boolean (((order) <> (Inspect.After))) } : got))
| Ast.Greater -> (({ machine = machine; value = Heap.Boolean (((order) = (Inspect.After))) } : got))
| Ast.Greater_or_equal -> (({ machine = machine; value = Heap.Boolean (((order) <> (Inspect.Before))) } : got))
| _ -> ((fault_got (machine) (("unsupported: arithmetic on strings (a coercion)" ^ ((line_note (site)))))))))
| _ -> ((fault_got (machine) ((let evaluated_1 = ((type_of ((machine).store) (left))) in
let evaluated_2 = ((type_of ((machine).store) (right))) in
let evaluated_3 = ((line_note (site))) in
("unsupported: an operator on a " ^ evaluated_1 ^ " and a " ^ evaluated_2 ^ " (a coercion)" ^ evaluated_3))))))))

let kind_of (store : Heap_store.t) (id : int) : kind =
(match (Heap_store.cell (store) (id)) with
| (Heap.Object (_) | Heap.Instance (_, _)) -> (Object_kind)
| Heap.Array (items) -> (Array_kind ((Heap.Items.count items)))
| Heap.Fun (_) -> (Function_kind)
| Heap.Builtin (_, _) -> (Builtin_kind)
| Heap.Namespace (_, _) -> (Builtin_kind)
| Heap.Timer_handle (_) -> (Builtin_kind)
| Heap.Failure (_, _) -> (Error_kind)
| Heap.Map_of (_) -> (Map_kind)
| Heap.Set_of (_) -> (Set_kind)
| Heap.Iteration (_) -> (Iterator_kind)
| (Heap.Unready_variable | Heap.Variable (_) | Heap.Environment (_)) -> ((Crash.crash "ValueRules.kind_of: no JavaScript value refers to a VM box or an environment")))

let is_array_cell (store : Heap_store.t) (id : int) : bool =
(match (kind_of (store) (id)) with
| Array_kind (_) -> (true)
| _ -> (false))

let properties_left (store : Heap_store.t) (subject : Heap.value) (taken : Rstr.t Rlist.t) : (Heap.property Rlist.t, Run_status.refusal) result =
begin
let refused = Error (Run_status.Unsupported ("unsupported: `...rest` of anything but a plain object")) in
(match subject with
| Heap.Reference (id) -> ((match (Heap_store.cell (store) (id)) with
| Heap.Object (properties) -> (Ok ((Rlist.keep_if ((Inspect.properties_in_key_order (properties))) ((fun p ->
(not ((Rlist.contains ~eq:Rstr.is_eq (taken) ((p : Heap.property).key)))))))))
| Heap.Instance (_, _) -> (Error (Run_status.Unsupported (Inspect.instance_listed)))
| _ -> (refused)))
| _ -> (refused))
end

let destructure_message (subject : Heap.value) (properties : Ast.property_pattern list) (origin : origin) : Rstr.t =
begin
let nothing = (match subject with
| Heap.Null -> ("null")
| _ -> ("undefined")) in
let source = (match origin with
| Written (expression) -> ((source_text (expression)))
| Argument -> ((match subject with
| Heap.Null -> ("object null")
| _ -> ("undefined")))
| Nested -> (nothing)) in
(match (origin, properties) with
| (Nested, (first : Ast.property_pattern) :: _) -> (("Cannot read properties of " ^ (nothing) ^ " (reading '" ^ (first.key) ^ "')"))
| (_, (first : Ast.property_pattern) :: _) -> (("Cannot destructure property '" ^ (first.key) ^ "' of '" ^ (source) ^ "' as it is " ^ (nothing) ^ "."))
| (_, []) -> (("Cannot destructure '" ^ (source) ^ "' as it is " ^ (nothing) ^ ".")))
end

let with_not_iterable (machine : machine) (subject : Heap.value) (origin : origin) (site : Lexer.source_position) : machine =
begin
let message = (match origin with
| Written (expression) -> ((((source_text (expression))) ^ " is not iterable"))
| _ -> (begin
let shown = (match subject with
| Heap.Number (number) -> (("number " ^ ((Number_text.number_text (number)))))
| Heap.Boolean (truth) -> ((if truth then (begin
"boolean true"
end)
else (begin
"boolean false"
end)))
| Heap.Null -> ("object null")
| _ -> ((type_of ((machine).store) (subject)))) in
((shown) ^ " is not iterable (cannot read property Symbol(Symbol.iterator))")
end)) in
(with_error (machine) (Heap.Type_error) (message) (site))
end

let is_prototype_name (key : Rstr.t) : bool =
(Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "toString"; "hasOwnProperty"; "valueOf"; "constructor"; "isPrototypeOf"; "propertyIsEnumerable"; "toLocaleString"; "__proto__" ])) (key))

let missing_property (machine : machine) ~key:(key) ~site:(site) : got =
(if (is_prototype_name (key)) then (begin
(fault_got (machine) (("unsupported: Object.prototype's `" ^ (key) ^ "`" ^ ((line_note (site))))))
end)
else (begin
({ machine = machine; value = Heap.Undefined } : got)
end))

(* Why a unit of a character past U+FFFF can't be read or cut alone: its
   half would be a lone surrogate, which the VM's UTF-8 texts can't hold. *)
let lone_surrogate_why : Rstr.t = "unsupported: half of a character past U+FFFF (a lone surrogate)"

(* The text from UTF-16 unit [first] up to [last], or a refusal when either
   cut falls between a pair's halves; [first] <= [last], both in range. *)
let units_sliced (text : Text_value.t) ~(first : int) ~(last : int) : (Heap.value, Rstr.t) result =
  match (Text_value.byte_of_unit text first, Text_value.byte_of_unit text last) with
  | Some start_byte, Some end_byte ->
    if end_byte <= start_byte then Ok (Heap.Text Text_value.empty)
    else Ok (Heap.Text (Text_value.sub text ~start_byte ~length_in_bytes:(end_byte - start_byte)))
  | _ -> Error lone_surrogate_why

(* The one-unit text at a UTF-16 position, or undefined past its end; half
   of a character past U+FFFF is refused. *)
let char_at (machine : machine) (text : Text_value.t) (position : int) (site : Lexer.source_position) : got =
if position >= Text_value.length_in_utf16_units text then { machine; value = Heap.Undefined }
else
  match units_sliced text ~first:position ~last:(position + 1) with
  | Ok value -> { machine; value }
  | Error why -> fault_got machine (why ^ line_note site)

let collection_name (collection : collection) : Rstr.t =
(match collection with
| Is_map -> ("Map")
| Is_set -> ("Set"))

let collection_property (machine : machine) (collection : collection) (table : Heap.table) (key : Rstr.t) (site : Lexer.source_position) : got =
(if (Rstr.is_eq (key) ("size")) then (begin
({ machine = machine; value = Heap.Number ((U64.to_f64 ((table : Heap.table).size))) } : got)
end)
else ((if (((is_prototype_name (key))) || ((Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "get"; "set"; "add"; "has"; "delete"; "clear"; "forEach"; "keys"; "values"; "entries" ])) (key)))) then (begin
(fault_got (machine) (("unsupported: the " ^ ((collection_name (collection))) ^ " method `" ^ (key) ^ "` outside a call" ^ ((line_note (site))))))
end)
else (begin
({ machine = machine; value = Heap.Undefined } : got)
end))))

(* port-suspect 4 long-function: 116 lines (Roc line 907) *)
let property (machine : machine) (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 907) *)
object_ : Heap.value) (key : Rstr.t) (site : Lexer.source_position) : got =
(match object_ with
| Heap.Reference (id) -> ((match (Heap_store.cell ((machine).store) (id)) with
| Heap.Object (properties) -> ((match (Heap.found_property (properties) (key)) with
| Some (found) -> ({ machine = machine; value = found } : got)
| None -> (missing_property (machine) ~key:(key) ~site:(site))))
| Heap.Instance (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 916) *)
class_, properties) -> ((match (instance_property ((machine).store) (({ class_ = class_; properties = properties; key = key } : Heap.instance_read))) with
| Ok (found) -> (({ machine = machine; value = found } : got))
| Error (Heap.Missing) -> ((missing_property (machine) ~key:(key) ~site:(site)))))
| Heap.Array (items) -> (begin
(if (Rstr.is_eq (key) ("length")) then (begin
({ machine = machine; value = Heap.Number ((U64.to_f64 ((Heap.Items.count items)))) } : got)
end)
else (begin
(match (Inspect.index_of_key (key)) with
| Ok (position) -> (({ machine = machine; value = Heap.Items.value_at items position } : got))
| Error (Inspect.Not_index) -> ((fault_got (machine) (("unsupported: the array property `" ^ (key) ^ "` outside a call" ^ ((line_note (site))))))))
end))
end)
| Heap.Namespace (name, properties) -> (begin
(match (Heap.found_property (properties) (key)) with
| Some (found) -> ({ machine = machine; value = found } : got)
| None -> (fault_got (machine) (("unsupported: `" ^ (name) ^ "." ^ (key) ^ "`" ^ ((line_note (site)))))))
end)
| Heap.Builtin (number, properties) -> (begin
(match (Heap.found_property (properties) (key)) with
| Some (found) -> ({ machine = machine; value = found } : got)
| None -> (fault_got (machine) (("unsupported: `" ^ ((Heap.native_name (number))) ^ "." ^ (key) ^ "`" ^ ((line_note (site)))))))
end)
| Heap.Fun (_) -> ((fault_got (machine) (("unsupported: a function's properties (`" ^ (key) ^ "`)" ^ ((line_note (site)))))))
| Heap.Timer_handle (_) -> ((fault_got (machine) (("unsupported: a timer's properties (`" ^ (key) ^ "`)" ^ ((line_note (site)))))))
| (Heap.Map_of (_) as cell) -> ((collection_property (machine) (Is_map) ((Heap.table_of (cell))) (key) (site)))
| (Heap.Set_of (_) as cell) -> ((collection_property (machine) (Is_set) ((Heap.table_of (cell))) (key) (site)))
| Heap.Iteration (_) -> ((fault_got (machine) (("unsupported: an iterator's properties and methods (`" ^ (key) ^ "`)" ^ ((line_note (site)))))))
| (Heap.Unready_variable | Heap.Variable (_) | Heap.Environment (_)) -> ((Crash.crash "ValueRules.property: no JavaScript value refers to a VM box or an environment"))
| Heap.Failure (name, message) -> ((match key with
| "name" -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((Heap.error_name_text (name))))) } : got))
| "message" -> (({ machine = machine; value = Heap.Text ((Text_value.of_string (message))) } : got))
| _ -> (begin
(if (((Rstr.is_eq (key) ("stack"))) || ((is_prototype_name (key)))) then (begin
(fault_got (machine) (("unsupported: an error's `" ^ (key) ^ "`" ^ ((line_note (site))))))
end)
else (begin
({ machine = machine; value = Heap.Undefined } : got)
end))
end)))))
| Heap.Text (text) -> (begin
(if (Rstr.is_eq (key) ("length")) then (begin
(* JavaScript's length, in UTF-16 code units, kept beside the text. *)
({ machine = machine; value = Heap.Number ((float_of_int ((Text_value.length_in_utf16_units (text))))) } : got)
end)
else (begin
(match (Inspect.index_of_key (key)) with
| Ok (position) -> ((char_at (machine) (text) (position) (site)))
| Error (Inspect.Not_index) -> ((fault_got (machine) (("unsupported: the string property `" ^ (key) ^ "` outside a call" ^ ((line_note (site))))))))
end))
end)
| Heap.Null -> ((error_got (machine) (Heap.Type_error) (("Cannot read properties of null (reading '" ^ (key) ^ "')")) (site)))
| Heap.Undefined -> ((error_got (machine) (Heap.Type_error) (("Cannot read properties of undefined (reading '" ^ (key) ^ "')")) (site)))
| _ -> ((fault_got (machine) ((let evaluated_2 = ((type_of ((machine).store) (object_))) in
let evaluated_3 = ((line_note (site))) in
("unsupported: the property `" ^ (key) ^ "` of a " ^ evaluated_2 ^ evaluated_3))))))

let property_by_value (machine : machine) (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1083) *)
object_ : Heap.value) (key : Heap.value) (site : Lexer.source_position) : got =
(match (key_of (key)) with
| Ok (key_value) -> ((property (machine) (object_) (key_value) (site)))
| Error (Run_status.Unsupported (why)) -> ((fault_got (machine) (((why) ^ ((line_note (site))))))))

let indexed_value (machine : machine) (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1072) *)
object_ : Heap.value) (key : Heap.value) (site : Lexer.source_position) : got =
(match (object_, (index_of (key))) with
| (Heap.Reference (id), Ok (position)) -> ((match (Heap_store.cell ((machine).store) (id)) with
| Heap.Array (items) -> (({ machine = machine; value = Heap.Items.value_at items position } : got))
| _ -> ((property_by_value (machine) (object_) (key) (site)))))
| (Heap.Text (text), Ok (position)) -> ((char_at (machine) (text) (position) (site)))
| _ -> ((property_by_value (machine) (object_) (key) (site))))

(* port-suspect 4 long-function: 74 lines (Roc line 1126) *)
let with_stored (machine : machine) (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1126) *)
object_ : Heap.value) (key : Heap.value) (value : Heap.value) (site : Lexer.source_position) : got =
(if (not ((is_running (machine)))) then (begin
({ machine = machine; value = value } : got)
end)
else (begin
(match object_ with
| Heap.Reference (id) -> ((match (kind_of ((machine).store) (id)) with
| Object_kind -> ((match (key_of (key)) with
(* Written, `__proto__` sets the object's prototype in node; the VM's
   objects have none to set, so it refuses rather than make a plain
   property node wouldn't. *)
| Ok ("__proto__") -> ((fault_got (machine) (("unsupported: writing `__proto__`, which sets an object's prototype" ^ ((line_note (site)))))))
| Ok (key_value) -> (({ machine = ({ (machine) with store = (Heap_store.with_property ((machine).store) (id) (key_value) (value)) } : machine); value = value } : got))
| Error (Run_status.Unsupported (why)) -> ((fault_got (machine) (((why) ^ ((line_note (site)))))))))
| Array_kind (length) -> (begin
(match (index_of (key)) with
| Ok (position) when (U64.is_lte (position) (length)) -> (({ machine = ({ (machine) with store = (Heap_store.with_item ((machine).store) (id) (position) (value)) } : machine); value = value } : got))
| Ok (_) -> ((fault_got (machine) (("unsupported: an array with holes (a write past its end)" ^ ((line_note (site)))))))
| Error (Inspect.Not_index) -> ((fault_got (machine) (("unsupported: writing an array's `length` or a named property" ^ ((line_note (site))))))))
end)
| Error_kind -> ((fault_got (machine) (("unsupported: writing a property of an error" ^ ((line_note (site)))))))
| (Map_kind | Set_kind) -> ((fault_got (machine) (("unsupported: writing a property of a Map or a Set (use its methods)" ^ ((line_note (site)))))))
| _ -> ((fault_got (machine) (("unsupported: writing a property of a function or a builtin" ^ ((line_note (site)))))))))
| (Heap.Null | Heap.Undefined) -> (begin
let nothing = (if ((object_) = (Heap.Null)) then (begin
"null"
end)
else (begin
"undefined"
end)) in
let setting = (match (key_of (key)) with
| Ok (text) -> ((" (setting '" ^ (text) ^ "')"))
| Error (_) -> ("")) in
(error_got (machine) (Heap.Type_error) (("Cannot set properties of " ^ (nothing) ^ (setting))) (site))
end)
| _ -> ((fault_got (machine) ((let evaluated_1 = ((type_of ((machine).store) (object_))) in
let evaluated_2 = ((line_note (site))) in
("unsupported: writing a property of a " ^ evaluated_1 ^ evaluated_2))))))
end))
