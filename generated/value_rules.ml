(* Generated from js/roc/ValueRules.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type throw = { value : Heap.value; site : Lexer.source_position }

type status = Running | Faulted of Rstr.t | Thrown of throw

type machine = { cells : Heap.cell Rlist.t; free : Heap.free; status : status }

type got = { machine : machine; value : Heap.value }

type evaluations = { machine : machine; values : Heap.value Rlist.t }

type conversion_kind = Absent | Callable | Not_callable

type conversion_asked = { subject : Heap.value; key : Rstr.t }

type origin = Written of Roc_shaped_ast.expression | Argument | Nested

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

exception Fault of Inspect.line_of_error

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let max_depth : int = 10000

let line_note (site : Lexer.source_position) : Rstr.t =
(" (line " ^ ((U64.to_str ((site : Lexer.source_position).line))) ^ ")")

let type_of (cells : Heap.cell Rlist.t) (subject : Heap.value) : Rstr.t =
(match subject with
| Heap.Number (_) -> ("number")
| Heap.Text (_) -> ("string")
| Heap.Boolean (_) -> ("boolean")
| Heap.Null -> ("object")
| Heap.Undefined -> ("undefined")
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Fun (_) -> ("function")
| Heap.Builtin (_, _) -> ("function")
| (Heap.Namespace ("Math", _) | Heap.Namespace ("console", _)) -> ("object")
| Heap.Namespace (_, _) -> ("function")
| _ -> ("object"))))

let conversion_kind (cells : Heap.cell Rlist.t) ~subject:(subject) ~key:(key) : conversion_kind =
begin
let held = (match subject with
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Object (properties) -> ((match (Rlist.find_first (properties) ((fun found ->
(Rstr.is_eq ((found : Heap.property).key) (key))))) with
| Ok (found) -> (Ok ((found : Heap.property).value))
| Error (No_match) -> (Error (Heap.Missing))))
| Heap.Instance (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 328) *)
class_, properties) -> (begin
let read = ({ class_ = class_; properties = properties; key = key } : Heap.instance_read) in
(Heap.instance_property (cells) (read))
end)
| _ -> (Error (Heap.Missing))))
| _ -> (Error (Heap.Missing))) in
(match held with
| Ok (value) when (Rstr.is_eq ((type_of (cells) (value))) ("function")) -> (Callable)
| Ok (_) -> (Not_callable)
| Error (Heap.Missing) -> (Absent))
end

let conversion_unsupported (key : Rstr.t) : Rstr.t =
("unsupported: the property `" ^ (key) ^ "` of an object, which node would call here")

let primitive_unsupported : Rstr.t = (Rstr.concat ("unsupported: an object whose `toString` and `valueOf` give no primitive,") (" where node throws \"TypeError: Cannot convert object to primitive value\""))

(* port-suspect 4 long-function: 49 lines (Roc line 259) *)
let rec text_of_seen (cells : Heap.cell Rlist.t) (subject : Heap.value) (seen : int Rlist.t) : Rstr.t =
(match subject with
| Heap.Number (number) -> ((Number_text.number_text (number)))
| Heap.Text (text) -> (text)
| Heap.Boolean (truth) -> ((if truth then (begin
"true"
end)
else (begin
"false"
end)))
| Heap.Null -> ("null")
| Heap.Undefined -> ("undefined")
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Array (items) -> (begin
(if (Rlist.contains ~eq:U64.is_eq (seen) (id)) then (begin
(raise (Fault (Inspect.Unsupported ("unsupported: turning a circular array into text"))))
end)
else (begin
let parts = ref (Rlist.empty) in
Rlist.iter (items) (fun item ->
begin
let part = (match item with
| Heap.Null -> ("")
| Heap.Undefined -> ("")
| _ -> ((text_of_seen (cells) (item) (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 281) *)
(Rlist.append (seen) (id)))))) in
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 283) *)
(Rlist.append (!parts) (part));
()
end);
(Rstr.join_with (!parts) (","))
end))
end)
| (Heap.Object (_) | Heap.Instance (_, _)) -> (begin
let shown = (conversion_kind (cells) ~subject:(subject) ~key:("toString")) in
let valued = (conversion_kind (cells) ~subject:(subject) ~key:("valueOf")) in
let called = (fun key ->
Error (Inspect.Unsupported ((conversion_unsupported (key))))) in
(match (shown, valued) with
| (Absent, _) -> ("[object Object]")
| (Callable, _) -> ((or_fault ((called ("toString")))))
| (Not_callable, Callable) -> ((or_fault ((called ("valueOf")))))
| (Not_callable, _) -> ((raise (Fault (Inspect.Unsupported (primitive_unsupported))))))
end)
| Heap.Map_of (_) -> ("[object Map]")
| Heap.Set_of (_) -> ("[object Set]")
| Heap.Failure (name, "") -> ((Heap.error_name_text (name)))
| Heap.Failure (name, message) -> ((((Heap.error_name_text (name))) ^ ": " ^ (message)))
| _ -> ((raise (Fault (Inspect.Unsupported ("unsupported: turning a function or a builtin object into text"))))))))

let text_of (cells : Heap.cell Rlist.t) (subject : Heap.value) : (Rstr.t, Inspect.line_of_error) result =
(match ((text_of_seen (cells) (subject) (Rlist.empty))) with value -> Ok value | exception Fault error -> Error error)

let uncaught_ending (cells : Heap.cell Rlist.t) (value : Heap.value) (site : Lexer.source_position) : uncaught_ending_result =
begin
let shown = (match value with
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Failure (_, _) -> ((text_of (cells) (value)))
| _ -> ((Inspect.line_of (cells) ((Rlist.of_list [ value ]))))))
| _ -> ((Inspect.line_of (cells) ((Rlist.of_list [ value ]))))) in
(match shown with
| Ok (text) -> (begin
let first = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 79) *)
(match (Rlist.first ((Rstr.split_on (text) ("\n")))) with Ok value -> value | Error _ -> (Crash.crash "ValueRules.uncaught_ending: a split has a first piece")) in
Uncaught (("Uncaught " ^ (first) ^ ((line_note (site)))))
end)
| Error (Inspect.Unsupported (why)) -> ((Faulted (((why) ^ ", thrown and not caught" ^ ((line_note (site))))) : uncaught_ending_result)))
end

let alloc (machine : machine) (cell : Heap.cell) : got =
begin
let ({ cells = cells; free = free; status = status; _ } : machine) = machine in
let made = (Heap.allocated (cells) (free) (cell)) in
({ machine = ({ cells = (made : Heap.allocated).cells; free = (made : Heap.allocated).free; status = status } : machine); value = Heap.Reference ((made : Heap.allocated).id) } : got)
end

let is_running (machine : machine) : bool =
(match (machine).status with
| Running -> (true)
| _ -> (false))

let with_fault (machine : machine) (why : Rstr.t) : machine =
(match (machine).status with
| Running -> (({ (machine) with status = (Faulted (why) : status) } : machine))
| _ -> (machine))

let with_thrown (machine : machine) (value : Heap.value) (site : Lexer.source_position) : machine =
(match (machine).status with
| Running -> (({ (machine) with status = Thrown (({ value = value; site = site } : throw)) } : machine))
| _ -> (machine))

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

let rec source_text (expression : Roc_shaped_ast.expression) : Rstr.t =
(match expression with
| Roc_shaped_ast.Name (name, _, _) -> (name)
| Roc_shaped_ast.Member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 149) *)
object_, key, _) -> ((((source_text (object_))) ^ "." ^ (key)))
| Roc_shaped_ast.Index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 150) *)
object_, key, _) -> ((let evaluated_1 = ((source_text (object_))) in
let evaluated_2 = ((source_text (key))) in
(evaluated_1 ^ "[" ^ evaluated_2 ^ "]")))
| Roc_shaped_ast.Call (callee, _, _) -> ((((source_text (callee))) ^ "(...)"))
| Roc_shaped_ast.Optional_member (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 152) *)
object_, key, _) -> ((((source_text (object_))) ^ "?." ^ (key)))
| Roc_shaped_ast.Optional_index (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 153) *)
object_, key, _) -> ((let evaluated_1 = ((source_text (object_))) in
let evaluated_2 = ((source_text (key))) in
(evaluated_1 ^ "?.[" ^ evaluated_2 ^ "]")))
| Roc_shaped_ast.Optional_call (callee, _, _) -> ((((source_text (callee))) ^ "?.(...)"))
| Roc_shaped_ast.Chain (chain) -> ((source_text (chain)))
| Roc_shaped_ast.Number (number, _) -> ((Number_text.number_text (number)))
| Roc_shaped_ast.Text (text) -> (("\"" ^ (text) ^ "\""))
| Roc_shaped_ast.Boolean (truth) -> ((if truth then (begin
"true"
end)
else (begin
"false"
end)))
| Roc_shaped_ast.Null -> ("null")
| Roc_shaped_ast.Undefined -> ("undefined")
| Roc_shaped_ast.Object_lit (list_items_1) when (match Rlist.first_items list_items_1 1 with [] -> true | _ -> false) -> ("{}")
| Roc_shaped_ast.Object_lit (_) -> ("{(intermediate value)}")
| Roc_shaped_ast.Array_lit (items, _) -> (begin
let shown = (Rlist.map (items) ((fun item ->
(match item with
| Roc_shaped_ast.Single (single) -> ((source_text (single)))
| Roc_shaped_ast.Spread (_, _) -> ("(intermediate value)"))))) in
("[" ^ ((Rstr.join_with (shown) (","))) ^ "]")
end)
| _ -> ("(intermediate value)"))

let characters (text : Rstr.t) : Rstr.t Rlist.t =
begin
let bytes = (Rstr.to_utf8 (text)) in
let out = (Rlist.empty) in
let i = (0) in
let rec loop_1 i out =
(if (U64.is_lt (i) ((Rlist.len (bytes)))) then (begin
let lead = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 188) *)
(match (Rlist.get (bytes) (i)) with Ok value -> value | Error _ -> (Crash.crash "ValueRules.characters: inside the text")) in
let width = (if (U8.is_gte (lead) (0xF0)) then (begin
4
end)
else ((if (U8.is_gte (lead) (0xE0)) then (begin
3
end)
else ((if (U8.is_gte (lead) (0xC0)) then (begin
2
end)
else (begin
1
end)))))) in
let out = (Rlist.append (out) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 199) *)
(match (Rstr.from_utf8 ((Rlist.sublist (bytes) ~start:(i) ~len:(width)))) with Ok value -> value | Error _ -> (Crash.crash "ValueRules.characters: a whole character")))) in
let i = (U64.plus (i) (width)) in
(loop_1 (i) (out))
end)
else (out))
in
loop_1 i out
end

let is_truthy (subject : Heap.value) : bool =
(match subject with
| Heap.Number (number) -> ((not ((((F64.is_eq (number) (0.0))) || ((F64.is_nan (number)))))))
| Heap.Text (text) -> ((not ((Rstr.is_empty (text)))))
| Heap.Boolean (truth) -> (truth)
| Heap.Null -> (false)
| Heap.Undefined -> (false)
| Heap.Reference (_) -> (true))

let is_strictly_equal (left : Heap.value) (right : Heap.value) : bool =
(match (left, right) with
| (Heap.Number (x), Heap.Number (y)) -> ((F64.is_eq (x) (y)))
| (Heap.Text (x), Heap.Text (y)) -> ((Rstr.is_eq (x) (y)))
| (Heap.Boolean (x), Heap.Boolean (y)) -> ((Bool.equal (x) (y)))
| (Heap.Null, Heap.Null) -> (true)
| (Heap.Undefined, Heap.Undefined) -> (true)
| (Heap.Reference (x), Heap.Reference (y)) -> ((U64.is_eq (x) (y)))
| _ -> (false))

let is_same_value_zero (left : Heap.value) (right : Heap.value) : bool =
(match (left, right) with
| (Heap.Number (x), Heap.Number (y)) -> ((((F64.is_eq (x) (y))) || ((((F64.is_nan (x))) && ((F64.is_nan (y)))))))
| _ -> ((is_strictly_equal (left) (right))))

let added_text (cells : Heap.cell Rlist.t) (subject : Heap.value) : (Rstr.t, Inspect.line_of_error) result =
(if (((conversion_kind (cells) ~subject:(subject) ~key:("valueOf"))) = (Callable)) then (begin
Error (Inspect.Unsupported ((conversion_unsupported ("valueOf"))))
end)
else (begin
(text_of (cells) (subject))
end))

let builtin_constructor (cells : Heap.cell Rlist.t) (subject : Heap.value) : Rstr.t option =
(match subject with
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Namespace (name, _) when (Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "Object"; "Array"; "Number" ])) (name)) -> (Some (name))
| Heap.Builtin (Heap.String_of, _) -> (Some ("String"))
| _ -> (None)))
| _ -> (None))

let key_of (subject : Heap.value) : (Rstr.t, Inspect.line_of_error) result =
(match subject with
| Heap.Number (number) -> (Ok ((Number_text.number_text (number))))
| Heap.Text (text) -> (Ok (text))
| Heap.Boolean (truth) -> (Ok ((if truth then (begin
"true"
end)
else (begin
"false"
end))))
| Heap.Null -> (Ok ("null"))
| Heap.Undefined -> (Ok ("undefined"))
| Heap.Reference (_) -> (Error (Inspect.Unsupported ("unsupported: an object or array as a property key"))))

let index_of (subject : Heap.value) : (int, Inspect.index_of_key_error) result =
(match subject with
| Heap.Number (number) -> (begin
(if (((F64.is_gte (number) (0.0))) && ((((F64.is_lt (number) (4294967295.0))) && ((F64.is_eq ((F64.div_trunc_by (number) (1.0))) (number)))))) then (begin
(Rtry.map_err ((F64.to_u64_try (number))) ((fun _ ->
Inspect.Not_index)))
end)
else (begin
Error (Inspect.Not_index)
end))
end)
| Heap.Text (text) -> ((Inspect.index_of_key (text)))
| _ -> (Error (Inspect.Not_index)))

let ordering_of_text (left : Rstr.t) (right : Rstr.t) : Inspect.properties_in_key_order_after_before_same =
begin
let x = (Rstr.to_utf8 (left)) in
let y = (Rstr.to_utf8 (right)) in
let i = ref (0) in
let answer = ref (Inspect.Same) in
let deciding = ref (true) in
while !deciding do
begin
(match (let evaluated_1 = (Rlist.get (x) (!i)) in
let evaluated_2 = (Rlist.get (y) (!i)) in
(evaluated_1, evaluated_2)) with
| (Ok (left_byte), Ok (right_byte)) -> (begin
(if (U8.is_lt (left_byte) (right_byte)) then (begin
answer := Inspect.Before;
deciding := false;
()
end)
else ((if (U8.is_gt (left_byte) (right_byte)) then (begin
answer := Inspect.After;
deciding := false;
()
end)
else (begin
i := ((!i) + (1));
()
end))))
end)
| (Error (_), Ok (_)) -> (begin
answer := Inspect.Before;
deciding := false;
()
end)
| (Ok (_), Error (_)) -> (begin
answer := Inspect.After;
deciding := false;
()
end)
| (Error (_), Error (_)) -> (begin
deciding := false;
()
end))
end
done;
!answer
end

let shown_value (cells : Heap.cell Rlist.t) (subject : Heap.value) : Rstr.t =
(match subject with
| Heap.Text (text) -> ((Inspect.escaped_text (text)))
| _ -> (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 451) *)
(match (Inspect.inspect (cells) (subject)) with Ok value -> value | Error _ -> (type_of (cells) (subject)))))

let is_nullish (subject : Heap.value) : bool =
((((subject) = (Heap.Null))) || (((subject) = (Heap.Undefined))))

let indexed_properties (items : Heap.value Rlist.t) : Heap.property Rlist.t =
(Rlist.map_with_index (items) ((fun item position ->
({ key = (U64.to_str (position)); value = item } : Heap.property))))

let is_ascii (text : Rstr.t) : bool =
(Rlist.all ((Rstr.to_utf8 (text))) ((fun byte ->
(U8.is_lt (byte) (128)))))

let spread_properties (cells : Heap.cell Rlist.t) (subject : Heap.value) : (Heap.property Rlist.t, Inspect.line_of_error) result =
(match subject with
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Object (properties) -> (Ok ((Inspect.properties_in_key_order (properties))))
| Heap.Array (items) -> (Ok ((indexed_properties (items))))
| Heap.Instance (_, _) -> (Error (Inspect.Unsupported (Inspect.instance_listed)))
| _ -> (Ok (Rlist.empty))))
| Heap.Text (text) -> (begin
(if (is_ascii (text)) then (begin
Ok ((indexed_properties ((Rlist.map ((characters (text))) ((fun character ->
Heap.Text (character)))))))
end)
else (begin
Error (Inspect.Unsupported ("unsupported: spreading a string with non-ASCII text into an object"))
end))
end)
| _ -> (Ok (Rlist.empty)))

let items_of (cells : Heap.cell Rlist.t) (id : int) : Heap.value Rlist.t =
(match (Heap.cell_at (cells) (id)) with
| Heap.Array (items) -> (items)
| _ -> ((Crash.crash "ValueRules.items_of: the interpreter asks only an array for its items")))

let is_numbered (arguments : Heap.value Rlist.t) (numbered : int Rlist.t) : bool =
(Rlist.all (numbered) ((fun place ->
(match (Rlist.get (arguments) (place)) with
| (Ok (Heap.Number (_)) | Ok (Heap.Undefined) | Error (Out_of_bounds)) -> (true)
| Ok (_) -> (false)))))

let numbered_places (arguments : Heap.value Rlist.t) (numbered : int Rlist.t) : Heap.value Rlist.t option =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 509) *)
let exception Early_return of Heap.value Rlist.t option in
try
begin
let out = ref (Rlist.empty) in
let place = ref (0) in
Rlist.iter (arguments) (fun given ->
begin
let made = (if (Rlist.contains ~eq:U64.is_eq (numbered) (!place)) then (begin
(match given with
| (Heap.Null | Heap.Boolean (false)) -> (Heap.Number (0.0))
| Heap.Boolean (true) -> (Heap.Number (1.0))
| Heap.Text (text) -> ((match (Inspect.index_of_key (text)) with
| Ok (index) -> (Heap.Number ((U64.to_f64 (index))))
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
Some (!out)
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

let is_callable (cells : Heap.cell Rlist.t) (value : Heap.value) : bool =
(match value with
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Fun (_) -> (true)
| Heap.Builtin (_, _) -> (true)
| _ -> (false)))
| _ -> (false))

let unready_message (name : Rstr.t) : Rstr.t =
("Cannot access '" ^ (name) ^ "' before initialization")

let missing_name_got (machine : machine) (name : Rstr.t) (site : Lexer.source_position) : got =
(if (Roc_shaped_ast.is_node_global (name)) then (begin
(fault_got (machine) (("unsupported: the builtin `" ^ (name) ^ "`" ^ ((line_note (site))))))
end)
else (begin
(error_got (machine) (Heap.Reference_error) (((name) ^ " is not defined")) (site))
end))

let word_of (number : float) : int =
(if (((F64.is_nan (number))) || ((F64.is_infinite (number)))) then (begin
0
end)
else (begin
let whole = (F64.div_trunc_by ((F64.rem_by (number) (4294967296.0))) (1.0)) in
let wrapped = (if (F64.is_lt (whole) (0.0)) then (begin
(F64.plus (whole) (4294967296.0))
end)
else (begin
whole
end)) in
(match (F64.floor_to_i64_try (wrapped)) with
| Ok (bits) -> ((I64.to_u32_wrap (bits)))
| Error (_) -> ((Crash.crash "ValueRules.word_of: a whole number below 2^32")))
end))

let bit_not (number : float) : float =
(I32.to_f64 ((U32.to_i32_wrap ((U32.bitwise_not ((word_of (number))))))))

let unary (machine : machine) (operator : Roc_shaped_ast.unary_operator) (subject : Heap.value) (site : Lexer.source_position) : got =
(match operator with
| Roc_shaped_ast.Not -> (({ machine = machine; value = Heap.Boolean ((not ((is_truthy (subject))))) } : got))
| Roc_shaped_ast.Type_of -> (({ machine = machine; value = Heap.Text ((type_of ((machine).cells) (subject))) } : got))
| Roc_shaped_ast.Negate -> ((match subject with
| Heap.Number (number) -> (({ machine = machine; value = Heap.Number ((F64.negate (number))) } : got))
| _ -> ((fault_got (machine) ((let evaluated_1 = ((type_of ((machine).cells) (subject))) in
let evaluated_2 = ((line_note (site))) in
("unsupported: `-` on a " ^ evaluated_1 ^ " (a coercion)" ^ evaluated_2)))))))
| Roc_shaped_ast.Plus -> ((match subject with
| Heap.Number (number) -> (({ machine = machine; value = Heap.Number (number) } : got))
| _ -> ((fault_got (machine) ((let evaluated_1 = ((type_of ((machine).cells) (subject))) in
let evaluated_2 = ((line_note (site))) in
("unsupported: `+` on a " ^ evaluated_1 ^ " (a coercion)" ^ evaluated_2)))))))
| Roc_shaped_ast.Bit_not -> ((match subject with
| Heap.Number (number) -> (({ machine = machine; value = Heap.Number ((bit_not (number))) } : got))
| _ -> (begin
let kind = (type_of ((machine).cells) (subject)) in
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
(match (let evaluated_1 = (added_text ((machine).cells) (left)) in
let evaluated_2 = (added_text ((machine).cells) (right)) in
(evaluated_1, evaluated_2)) with
| (Ok (x), Ok (y)) -> (({ machine = machine; value = Heap.Text ((Rstr.concat (x) (y))) } : got))
| (Error (Inspect.Unsupported (why)), _) -> ((fault_got (machine) (((why) ^ ((line_note (site)))))))
| (_, Error (Inspect.Unsupported (why))) -> ((fault_got (machine) (((why) ^ ((line_note (site))))))))
end)
else (begin
(fault_got (machine) ((let evaluated_1 = ((type_of ((machine).cells) (left))) in
let evaluated_2 = ((type_of ((machine).cells) (right))) in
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

let shift_count (number : float) : int =
(U32.to_u8_wrap ((U32.bitwise_and ((word_of (number))) (31))))

let signed_word (bits : int) : Heap.value =
Heap.Number ((I32.to_f64 ((U32.to_i32_wrap (bits)))))

let arithmetic (operator : Roc_shaped_ast.binary_operator) (x : float) (y : float) : Heap.value =
(match operator with
| Roc_shaped_ast.Subtract -> (Heap.Number ((F64.minus (x) (y))))
| Roc_shaped_ast.Multiply -> (Heap.Number ((F64.times (x) (y))))
| Roc_shaped_ast.Divide -> (Heap.Number ((F64.div_by (x) (y))))
| Roc_shaped_ast.Remainder -> (Heap.Number ((remainder (x) (y))))
| Roc_shaped_ast.Power -> (Heap.Number ((power (x) (y))))
| Roc_shaped_ast.Less -> (Heap.Boolean ((F64.is_lt (x) (y))))
| Roc_shaped_ast.Less_or_equal -> (Heap.Boolean ((F64.is_lte (x) (y))))
| Roc_shaped_ast.Greater -> (Heap.Boolean ((F64.is_gt (x) (y))))
| Roc_shaped_ast.Greater_or_equal -> (Heap.Boolean ((F64.is_gte (x) (y))))
| Roc_shaped_ast.Add -> (Heap.Number ((F64.plus (x) (y))))
| Roc_shaped_ast.Strict_equal -> (Heap.Boolean ((F64.is_eq (x) (y))))
| Roc_shaped_ast.Strict_not_equal -> (Heap.Boolean (not (F64.is_eq (x) (y))))
| Roc_shaped_ast.Bit_and -> ((signed_word ((let evaluated_1 = (word_of (x)) in
let evaluated_2 = (word_of (y)) in
(U32.bitwise_and (evaluated_1) (evaluated_2))))))
| Roc_shaped_ast.Bit_or -> ((signed_word ((let evaluated_1 = (word_of (x)) in
let evaluated_2 = (word_of (y)) in
(U32.bitwise_or (evaluated_1) (evaluated_2))))))
| Roc_shaped_ast.Bit_exclusive_or -> ((signed_word ((let evaluated_1 = (word_of (x)) in
let evaluated_2 = (word_of (y)) in
(U32.bitwise_xor (evaluated_1) (evaluated_2))))))
| Roc_shaped_ast.Shift_left -> ((signed_word ((let evaluated_1 = (word_of (x)) in
let evaluated_2 = (shift_count (y)) in
(U32.shl_wrap (evaluated_1) (evaluated_2))))))
| Roc_shaped_ast.Shift_right -> (Heap.Number ((I32.to_f64 ((let evaluated_1 = (U32.to_i32_wrap ((word_of (x)))) in
let evaluated_2 = (shift_count (y)) in
(I32.shr_wrap (evaluated_1) (evaluated_2)))))))
| Roc_shaped_ast.Shift_right_unsigned -> (Heap.Number ((U32.to_f64 ((let evaluated_1 = (word_of (x)) in
let evaluated_2 = (shift_count (y)) in
(U32.shr_zf_wrap (evaluated_1) (evaluated_2))))))))

(* port-suspect 4 long-function: 44 lines (Roc line 646) *)
let binary (machine : machine) (operator : Roc_shaped_ast.binary_operator) (left : Heap.value) (right : Heap.value) (site : Lexer.source_position) : got =
(match operator with
| Roc_shaped_ast.Strict_equal -> (({ machine = machine; value = Heap.Boolean ((is_strictly_equal (left) (right))) } : got))
| Roc_shaped_ast.Strict_not_equal -> (({ machine = machine; value = Heap.Boolean ((not ((is_strictly_equal (left) (right))))) } : got))
| Roc_shaped_ast.Add -> ((add (machine) (left) (right) (site)))
| _ -> ((match (left, right) with
| (Heap.Number (x), Heap.Number (y)) -> (({ machine = machine; value = (arithmetic (operator) (x) (y)) } : got))
| (Heap.Text (x), Heap.Text (y)) -> ((match operator with
| Roc_shaped_ast.Less -> (({ machine = machine; value = Heap.Boolean ((((ordering_of_text (x) (y))) = (Inspect.Before))) } : got))
| Roc_shaped_ast.Less_or_equal -> (({ machine = machine; value = Heap.Boolean ((((ordering_of_text (x) (y))) <> (Inspect.After))) } : got))
| Roc_shaped_ast.Greater -> (({ machine = machine; value = Heap.Boolean ((((ordering_of_text (x) (y))) = (Inspect.After))) } : got))
| Roc_shaped_ast.Greater_or_equal -> (({ machine = machine; value = Heap.Boolean ((((ordering_of_text (x) (y))) <> (Inspect.Before))) } : got))
| _ -> ((fault_got (machine) (("unsupported: arithmetic on strings (a coercion)" ^ ((line_note (site)))))))))
| _ -> ((fault_got (machine) ((let evaluated_1 = ((type_of ((machine).cells) (left))) in
let evaluated_2 = ((type_of ((machine).cells) (right))) in
let evaluated_3 = ((line_note (site))) in
("unsupported: an operator on a " ^ evaluated_1 ^ " and a " ^ evaluated_2 ^ " (a coercion)" ^ evaluated_3))))))))

let kind_of (cells : Heap.cell Rlist.t) (id : int) : kind =
(match (Heap.cell_at (cells) (id)) with
| (Heap.Object (_) | Heap.Instance (_, _)) -> (Object_kind)
| Heap.Array (items) -> (Array_kind ((Rlist.len (items))))
| Heap.Fun (_) -> (Function_kind)
| Heap.Builtin (_, _) -> (Builtin_kind)
| Heap.Namespace (_, _) -> (Builtin_kind)
| Heap.Timer_handle (_) -> (Builtin_kind)
| Heap.Failure (_, _) -> (Error_kind)
| Heap.Map_of (_) -> (Map_kind)
| Heap.Set_of (_) -> (Set_kind)
| Heap.Iteration (_) -> (Iterator_kind)
| (Heap.Unready_variable | Heap.Variable (_) | Heap.Environment (_) | Heap.Freed (_)) -> ((Crash.crash "ValueRules.kind_of: no JavaScript value refers to a VM box, an environment or a freed cell")))

let is_array_cell (cells : Heap.cell Rlist.t) (id : int) : bool =
(match (kind_of (cells) (id)) with
| Array_kind (_) -> (true)
| _ -> (false))

let properties_left (cells : Heap.cell Rlist.t) (subject : Heap.value) (taken : Rstr.t Rlist.t) : (Heap.property Rlist.t, Inspect.line_of_error) result =
begin
let refused = Error (Inspect.Unsupported ("unsupported: `...rest` of anything but a plain object")) in
(match subject with
| Heap.Reference (id) -> ((match (Heap.cell_at (cells) (id)) with
| Heap.Object (properties) -> (Ok ((Rlist.keep_if ((Inspect.properties_in_key_order (properties))) ((fun p ->
(not ((Rlist.contains ~eq:Rstr.is_eq (taken) ((p : Heap.property).key)))))))))
| Heap.Instance (_, _) -> (Error (Inspect.Unsupported (Inspect.instance_listed)))
| _ -> (refused)))
| _ -> (refused))
end

let destructure_message (subject : Heap.value) (properties : Roc_shaped_ast.property_pattern Rlist.t) (origin : origin) : Rstr.t =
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
(match (origin, (Rlist.first (properties))) with
| (Nested, Ok (first)) -> (("Cannot read properties of " ^ (nothing) ^ " (reading '" ^ ((first : Roc_shaped_ast.property_pattern).property_pattern_key) ^ "')"))
| (_, Ok (first)) -> (("Cannot destructure property '" ^ ((first : Roc_shaped_ast.property_pattern).property_pattern_key) ^ "' of '" ^ (source) ^ "' as it is " ^ (nothing) ^ "."))
| (_, Error (List_was_empty)) -> (("Cannot destructure '" ^ (source) ^ "' as it is " ^ (nothing) ^ ".")))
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
| _ -> ((type_of ((machine).cells) (subject)))) in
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

let char_at (machine : machine) (text : Rstr.t) (position : int) (site : Lexer.source_position) : got =
(if (not ((is_ascii (text)))) then (begin
(fault_got (machine) (("unsupported: indexing a string with non-ASCII text" ^ ((line_note (site))))))
end)
else (begin
(match (Rlist.get ((Rstr.to_utf8 (text))) (position)) with
| Ok (byte) -> (({ machine = machine; value = Heap.Text (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1065) *)
(match (Rstr.from_utf8 ((Rlist.of_list [ byte ]))) with Ok value -> value | Error _ -> (Crash.crash "ValueRules.char_at: an ASCII byte"))) } : got))
| Error (Out_of_bounds) -> (({ machine = machine; value = Heap.Undefined } : got)))
end))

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
| Heap.Reference (id) -> ((match (Heap.cell_at ((machine).cells) (id)) with
| Heap.Object (properties) -> ((if (Heap.has_property (properties) (key)) then (begin
({ machine = machine; value = (Heap.property_value (properties) (key)) } : got)
end)
else (begin
(missing_property (machine) ~key:(key) ~site:(site))
end)))
| Heap.Instance (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 916) *)
class_, properties) -> ((match (Heap.instance_property ((machine).cells) (({ class_ = class_; properties = properties; key = key } : Heap.instance_read))) with
| Ok (found) -> (({ machine = machine; value = found } : got))
| Error (Heap.Missing) -> ((missing_property (machine) ~key:(key) ~site:(site)))))
| Heap.Array (items) -> (begin
(if (Rstr.is_eq (key) ("length")) then (begin
({ machine = machine; value = Heap.Number ((U64.to_f64 ((Rlist.len (items))))) } : got)
end)
else (begin
(match (Inspect.index_of_key (key)) with
| Ok (position) -> (({ machine = machine; value = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 927) *)
(match (Rlist.get (items) (position)) with Ok value -> value | Error _ -> Heap.Undefined) } : got))
| Error (Inspect.Not_index) -> ((fault_got (machine) (("unsupported: the array property `" ^ (key) ^ "` outside a call" ^ ((line_note (site))))))))
end))
end)
| Heap.Namespace (name, properties) -> (begin
(if (Heap.has_property (properties) (key)) then (begin
({ machine = machine; value = (Heap.property_value (properties) (key)) } : got)
end)
else (begin
(fault_got (machine) (("unsupported: `" ^ (name) ^ "." ^ (key) ^ "`" ^ ((line_note (site))))))
end))
end)
| Heap.Builtin (number, properties) -> (begin
(if (Heap.has_property (properties) (key)) then (begin
({ machine = machine; value = (Heap.property_value (properties) (key)) } : got)
end)
else (begin
(fault_got (machine) (("unsupported: `" ^ ((Heap.native_name (number))) ^ "." ^ (key) ^ "`" ^ ((line_note (site))))))
end))
end)
| Heap.Fun (_) -> ((fault_got (machine) (("unsupported: a function's properties (`" ^ (key) ^ "`)" ^ ((line_note (site)))))))
| Heap.Timer_handle (_) -> ((fault_got (machine) (("unsupported: a timer's properties (`" ^ (key) ^ "`)" ^ ((line_note (site)))))))
| (Heap.Map_of (_) as cell) -> ((collection_property (machine) (Is_map) ((Heap.table_of (cell))) (key) (site)))
| (Heap.Set_of (_) as cell) -> ((collection_property (machine) (Is_set) ((Heap.table_of (cell))) (key) (site)))
| Heap.Iteration (_) -> ((fault_got (machine) (("unsupported: an iterator's properties and methods (`" ^ (key) ^ "`)" ^ ((line_note (site)))))))
| (Heap.Unready_variable | Heap.Variable (_) | Heap.Environment (_) | Heap.Freed (_)) -> ((Crash.crash "ValueRules.property: no JavaScript value refers to a VM box, an environment or a freed cell"))
| Heap.Failure (name, message) -> ((match key with
| "name" -> (({ machine = machine; value = Heap.Text ((Heap.error_name_text (name))) } : got))
| "message" -> (({ machine = machine; value = Heap.Text (message) } : got))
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
(if (is_ascii (text)) then (begin
({ machine = machine; value = Heap.Number ((U64.to_f64 ((Rstr.count_utf8_bytes (text))))) } : got)
end)
else (begin
(fault_got (machine) (("unsupported: the length of a string with non-ASCII text" ^ ((line_note (site))))))
end))
end)
else (begin
(match (Inspect.index_of_key (key)) with
| Ok (position) -> ((char_at (machine) (text) (position) (site)))
| Error (Inspect.Not_index) -> ((fault_got (machine) (("unsupported: the string property `" ^ (key) ^ "` outside a call" ^ ((line_note (site))))))))
end))
end)
| Heap.Null -> ((error_got (machine) (Heap.Type_error) (("Cannot read properties of null (reading '" ^ (key) ^ "')")) (site)))
| Heap.Undefined -> ((error_got (machine) (Heap.Type_error) (("Cannot read properties of undefined (reading '" ^ (key) ^ "')")) (site)))
| _ -> ((fault_got (machine) ((let evaluated_2 = ((type_of ((machine).cells) (object_))) in
let evaluated_3 = ((line_note (site))) in
("unsupported: the property `" ^ (key) ^ "` of a " ^ evaluated_2 ^ evaluated_3))))))

let property_by_value (machine : machine) (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1083) *)
object_ : Heap.value) (key : Heap.value) (site : Lexer.source_position) : got =
(match (key_of (key)) with
| Ok (key_value) -> ((property (machine) (object_) (key_value) (site)))
| Error (Inspect.Unsupported (why)) -> ((fault_got (machine) (((why) ^ ((line_note (site))))))))

let indexed_value (machine : machine) (
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 1072) *)
object_ : Heap.value) (key : Heap.value) (site : Lexer.source_position) : got =
(match (object_, (index_of (key))) with
| (Heap.Reference (id), Ok (position)) -> ((match (Heap.cell_at ((machine).cells) (id)) with
| Heap.Array (items) -> (({ machine = machine; value = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1075) *)
(match (Rlist.get (items) (position)) with Ok value -> value | Error _ -> Heap.Undefined) } : got))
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
| Heap.Reference (id) -> ((match (kind_of ((machine).cells) (id)) with
| Object_kind -> ((match (key_of (key)) with
| Ok (key_value) -> (({ machine = ({ (machine) with cells = (Heap.with_property ((machine).cells) (id) (key_value) (value)) } : machine); value = value } : got))
| Error (Inspect.Unsupported (why)) -> ((fault_got (machine) (((why) ^ ((line_note (site)))))))))
| Array_kind (length) -> (begin
(match (index_of (key)) with
| Ok (position) when (U64.is_lte (position) (length)) -> (({ machine = ({ (machine) with cells = (Heap.with_item ((machine).cells) (id) (position) (value)) } : machine); value = value } : got))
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
| _ -> ((fault_got (machine) ((let evaluated_1 = ((type_of ((machine).cells) (object_))) in
let evaluated_2 = ((line_note (site))) in
("unsupported: writing a property of a " ^ evaluated_1 ^ evaluated_2))))))
end))
