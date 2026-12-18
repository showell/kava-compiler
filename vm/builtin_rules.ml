(* Cut over from the transpiler's output for js/roc/BuiltinRules.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type number_argument_error = 
(* port-suspect 2 anonymous-union-type: named for the union number_argument takes as error (Roc line 72) *)
Not_number

type min_max_argument = 
(* port-suspect 2 anonymous-union-type: named for the union min_max takes as argument (Roc line 127) *)
Min | Max

type array_from_values_result = 
(* port-suspect 2 anonymous-record-type: named for the record array_from_values takes as result (Roc line 433) *)
{ machine : Value_rules.machine; listed : (Heap.value Rlist.t, Run_status.refusal) result }

type globals_result = 
(* port-suspect 2 anonymous-record-type: named for the record globals takes as result (Roc line 449) *)
{ store : Heap_store.t; values : Heap.value Rlist.t }

type constructed_collected_errors_nothing_program = 
(* port-suspect 2 anonymous-union-type: named for the union constructed builds (Roc line 28) *)
Collected of Value_rules.collection | Errors of Heap.error_name | Nothing | Program

type object_listing_not_listed_unsupported = 
(* port-suspect 2 anonymous-union-type: named for the union object_listing builds (Roc line 177) *)
Rstr.t option

type globals_name_value = 
(* port-suspect 2 anonymous-record-type: named for the record globals builds; it has the field types of Heap.Property under other names (Roc line 529) *)
{ name : Rstr.t; value : Heap.value }

let error_made (machine : Value_rules.machine) (name : Heap.error_name) (arguments : Builtin_arguments.t) (site : Lexer.source_position) : Value_rules.got =
begin
(* A message left out and an undefined one both give "". *)
let message = (if Builtin_arguments.is_absent arguments 0 then (Ok (""))
else ((Value_rules.text_of ((machine : Value_rules.machine).store) (Builtin_arguments.at arguments 0)))) in
(match message with
| Ok (text) -> ((Value_rules.alloc (machine) (Heap.Failure (name, text))))
| Error (Run_status.Unsupported (why)) -> ((Value_rules.fault_got (machine) (((why) ^ ((Value_rules.line_note (site))))))))
end

(* `new Array(n)` filled at once (Compile reads it only as `.fill`'s
   receiver): n items, each filled before any is read, so JavaScript's holes
   never show; a length no array has is node's RangeError. *)
let array_of_length (machine : Value_rules.machine) (length : Heap.value) (site : Lexer.source_position) : Value_rules.got =
(match length with
| Heap.Number (n) when ((Float.is_integer (n)) && ((n >= 0.0)) && ((n <= 4294967295.0))) -> ((Value_rules.alloc (machine) (Heap.array_of ((Rlist.of_list ((List.init ((int_of_float (n))) ((fun _ -> Heap.Undefined)))))))))
| Heap.Number _ -> ((Value_rules.error_got (machine) (Heap.Range_error) ("Invalid array length") (site)))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `new Array(x)` of anything but a length" ^ ((Value_rules.line_note (site))))))))

let constructed (machine : Value_rules.machine) (maker : Heap.value) (callee : Ast.expression) (arguments : Builtin_arguments.t) (site : Lexer.source_position) : Value_rules.got =
(if (not ((Value_rules.is_running (machine)))) then (begin
({ machine = machine; value = Heap.Undefined } : Value_rules.got)
end)
else (begin
let made = (match maker with
| Heap.Reference (id) -> ((match (Heap_store.cell ((machine : Value_rules.machine).store) (id)) with
| Heap.Builtin (Heap.Make_error (name), _) -> (Errors (name))
| Heap.Builtin (Heap.Make_map, _) -> (Collected (Value_rules.Is_map))
| Heap.Builtin (Heap.Make_set, _) -> (Collected (Value_rules.Is_set))
| Heap.Fun (_) -> (Program)
| _ -> (Nothing)))
| _ -> (Nothing)) in
(match made with
| Errors (name) -> ((error_made (machine) (name) (arguments) (site)))
| Collected (collection) -> ((Collection_rules.collection_made (machine) (collection) (arguments) (site)))
| Program -> ((Value_rules.fault_got (machine) (("unsupported: `new` on a function of the program (constructors and prototypes)" ^ ((Value_rules.line_note (site)))))))
| Nothing -> ((match (Value_rules.builtin_constructor ((machine : Value_rules.machine).store) (maker)) with
| Some (name) -> ((Value_rules.fault_got (machine) (("unsupported: `new` of the builtin `" ^ (name) ^ "`" ^ ((Value_rules.line_note (site)))))))
| None -> ((Value_rules.error_got (machine) (Heap.Type_error) ((((Value_rules.source_text (callee))) ^ " is not a constructor")) (site))))))
end))

let math (machine : Value_rules.machine) (name : Rstr.t) (arguments : Builtin_arguments.t) (
(* port-suspect 1 keyword-rename: function is an OCaml keyword (Roc line 80) *)
function_ : (float -> float)) (site : Lexer.source_position) : Value_rules.got =
(match (Builtin_arguments.number_at arguments 0) with
| Some (number) -> (({ machine = machine; value = Heap.Number ((function_ (number))) } : Value_rules.got))
| None -> ((Value_rules.fault_got (machine) (("unsupported: Math." ^ (name) ^ " of anything but a number" ^ ((Value_rules.line_note (site))))))))

let floor (number : float) : float =
(if (((F64.is_nan (number))) || ((((F64.is_infinite (number))) || ((F64.is_eq (number) (0.0)))))) then (begin
number
end)
else (begin
(F64.div_floor_by (number) (1.0))
end))

let array_like (store : Heap_store.t) (source : Heap.value) : (Heap.value Rlist.t, Run_status.refusal) result =
(match source with
| Heap.Reference (id) -> (begin
let properties = (match (Heap_store.cell (store) (id)) with
| (Heap.Object (held) | Heap.Instance (_, held)) -> (held)
| _ -> (Heap.Properties.created ())) in
(match (Heap.property_value (properties) ("length")) with
| Heap.Number (length) when (((F64.is_gte (length) (0.0))) && ((((F64.is_eq ((F64.div_trunc_by (length) (1.0))) (length))) && ((F64.is_lte (length) (10000000.0)))))) -> (begin
let count = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 110) *)
(match (F64.to_u64_try (length)) with Ok value -> value | Error _ -> 0) in
let values = ((Rlist.with_capacity (count))) in
let i = (0) in
let rec loop_1 i values =
(if (U64.is_lt (i) (count)) then (begin
let values = (Rlist.append (values) ((Heap.property_value (properties) ((U64.to_str (i)))))) in
let i = ((i) + (1)) in
(loop_1 (i) (values))
end)
else (Ok (values)))
in
loop_1 i values
end)
| Heap.Undefined -> (Ok (Rlist.empty))
| _ -> (Error (Run_status.Unsupported ("unsupported: `Array.from` of an object whose `length` is not a whole number up to 10,000,000"))))
end)
| (Heap.Number (_) | Heap.Boolean (_)) -> (Ok (Rlist.empty))
| _ -> (Error (Run_status.Unsupported ("unsupported: `Array.from` of null or undefined"))))

let min_max (machine : Value_rules.machine) (arguments : Builtin_arguments.t) (which : min_max_argument) (site : Lexer.source_position) : Value_rules.got =
begin
let best = ref ((match which with
| Min -> ((F64.div_by (1.0) (0.0)))
| Max -> ((F64.div_by (-1.0) (0.0))))) in
let ok = ref (true) in
Rlist.iter (Builtin_arguments.to_values arguments) (fun argument ->
begin
(match argument with
| Heap.Number (x) -> (begin
best := (if (((F64.is_nan (x))) || ((F64.is_nan (!best)))) then (begin
(F64.div_by (0.0) (0.0))
end)
else (begin
(match which with
| Min -> ((if (((F64.is_lt (x) (!best))) || ((((F64.is_eq (x) (0.0))) && ((F64.is_lt ((F64.div_by (1.0) (x))) (0.0)))))) then (begin
x
end)
else (begin
!best
end)))
| Max -> ((if (((F64.is_gt (x) (!best))) || ((((F64.is_eq (x) (0.0))) && ((((F64.is_gt ((F64.div_by (1.0) (x))) (0.0))) && ((F64.is_eq (!best) (0.0)))))))) then (begin
x
end)
else (begin
!best
end))))
end));
()
end)
| _ -> (begin
ok := false;
()
end))
end);
(if !ok then (begin
({ machine = machine; value = Heap.Number (!best) } : Value_rules.got)
end)
else (begin
(Value_rules.fault_got (machine) (("unsupported: Math.min or Math.max of anything but numbers" ^ ((Value_rules.line_note (site))))))
end))
end

(* port-suspect 4 long-function: 49 lines (Roc line 173) *)
let object_listing (machine : Value_rules.machine) (arguments : Builtin_arguments.t) (which : Heap.view) (site : Lexer.source_position) : Value_rules.got =
begin
let properties = (match (Builtin_arguments.at arguments 0) with
| Heap.Reference (id) -> ((match (Heap_store.cell ((machine : Value_rules.machine).store) (id)) with
| Heap.Object (listed) -> (Ok ((Inspect.properties_in_key_order (listed))))
| Heap.Instance (_, _) -> (Error (Some (Inspect.instance_listed)))
| Heap.Array (items) -> (begin
let listed' = ref (Rlist.empty) in
let i = ref (0) in
Heap.Items.iter (items) (fun item ->
begin
listed' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 182) *)
(Rlist.append (!listed') (({ key = (U64.to_str (!i)); value = item } : Heap.property)));
i := ((!i) + (1));
()
end);
Ok (!listed')
end)
| _ -> (Error (None))))
| _ -> (Error (None))) in
(match properties with
| Ok (listed) -> (begin
let s = ref (machine) in
let values = ref (Rlist.empty) in
Rlist.iter (listed) (fun parent ->
begin
let subject = (match which with
| Heap.Keys -> (Heap.Text ((Text_value.of_string ((parent : Heap.property).key))))
| Heap.Values -> ((parent : Heap.property).value)
| Heap.Entries -> (begin
let ({ machine = made; value = pair; _ } : Value_rules.got) = (Value_rules.alloc (!s) (Heap.array_of ((Rlist.of_list [ Heap.Text ((Text_value.of_string ((parent : Heap.property).key))); (parent : Heap.property).value ])))) in
s := made;
pair
end)) in
values := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 208) *)
(Rlist.append (!values) (subject));
()
end);
(Value_rules.alloc (!s) (Heap.array_of (!values)))
end)
| Error (Some (why)) -> (begin
let note = (Value_rules.line_note (site)) in
(Value_rules.fault_got (machine) (((why) ^ (note))))
end)
| Error (None) -> ((Value_rules.fault_got (machine) (("unsupported: Object.keys, values or entries of anything but an object or an array" ^ ((Value_rules.line_note (site))))))))
end

let array_from_values (machine : Value_rules.machine) (source : Heap.value) : array_from_values_result =
begin
let iterated = (Collection_rules.iterated (machine) (source)) in
let walked = (iterated : Collection_rules.iterated).machine in
let listed = (match (iterated : Collection_rules.iterated).values with
| Some (values) -> (Ok (values))
| None -> ((array_like ((walked : Value_rules.machine).store) (source)))) in
({ machine = walked; listed = listed } : array_from_values_result)
end

let is_mapped (arguments : Builtin_arguments.t) : bool =
(not (Builtin_arguments.is_absent arguments 1))

(* port-suspect 4 long-function: 196 lines (Roc line 227) *)
let native_called (machine : Value_rules.machine) (native : Heap.native) (arguments : Builtin_arguments.t) (site : Lexer.source_position) : Value_rules.got =
(match native with
| Heap.Floor -> ((math (machine) ("floor") (arguments) (floor) (site)))
| Heap.Ceil -> ((math (machine) ("ceil") (arguments) ((fun x ->
(F64.negate ((floor ((F64.negate (x)))))))) (site)))
| Heap.Round -> ((math (machine) ("round") (arguments) ((fun x ->
begin
let floored = (floor (x)) in
(if (F64.is_gte ((F64.minus (x) (floored))) (0.5)) then (begin
(if (((F64.is_lt (x) (0.0))) && ((F64.is_eq (floored) (-1.0)))) then (begin
-0.0
end)
else (begin
(F64.plus (floored) (1.0))
end))
end)
else (begin
floored
end))
end)) (site)))
| Heap.Trunc -> ((math (machine) ("trunc") (arguments) ((fun x ->
(if (((F64.is_nan (x))) || ((F64.is_infinite (x)))) then (begin
x
end)
else (begin
(F64.div_trunc_by (x) (1.0))
end)))) (site)))
| Heap.Abs -> ((math (machine) ("abs") (arguments) ((fun x ->
(F64.abs (x)))) (site)))
| Heap.Sign -> ((math (machine) ("sign") (arguments) ((fun x ->
(if (F64.is_gt (x) (0.0)) then (begin
1.0
end)
else ((if (F64.is_lt (x) (0.0)) then (begin
-1.0
end)
else (begin
x
end)))))) (site)))
| Heap.Sqrt -> ((math (machine) ("sqrt") (arguments) ((fun x ->
(if (F64.is_lt (x) (0.0)) then (begin
(F64.div_by (0.0) (0.0))
end)
else (begin
(F64.sqrt (x))
end)))) (site)))
| Heap.Sin -> ((math (machine) ("sin") (arguments) ((fun x ->
(F64.sin (x)))) (site)))
| Heap.Cos -> ((math (machine) ("cos") (arguments) ((fun x ->
(F64.cos (x)))) (site)))
| Heap.Tan -> ((math (machine) ("tan") (arguments) ((fun x ->
(F64.tan (x)))) (site)))
| Heap.Fround -> ((math (machine) ("fround") (arguments) ((fun x ->
(F32.to_f64 ((F64.to_f32_wrap (x)))))) (site)))
| Heap.Atan -> ((math (machine) ("atan") (arguments) ((fun x ->
(F64.atan (x)))) (site)))
| Heap.Pow -> ((match (let evaluated_1 = (Builtin_arguments.number_at arguments 0) in
let evaluated_2 = (Builtin_arguments.number_at arguments 1) in
(evaluated_1, evaluated_2)) with
| (Some (x), Some (y)) -> (({ machine = machine; value = Heap.Number ((Value_rules.power (x) (y))) } : Value_rules.got))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: Math.pow of anything but two numbers" ^ ((Value_rules.line_note (site)))))))))
(* Math.imul: each number's 32-bit word (ToInt32), their product modulo
   2^32, read as a signed word. *)
| Heap.Imul -> ((match (Builtin_arguments.number_at arguments 0, Builtin_arguments.number_at arguments 1) with
| (Some (x), Some (y)) -> (({ machine = machine; value = Heap.Number ((Int32.to_float ((Int32.mul (Js_word.word_of x) (Js_word.word_of y))))) } : Value_rules.got))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: Math.imul of anything but two numbers" ^ ((Value_rules.line_note (site)))))))))
| Heap.Min -> ((min_max (machine) (arguments) (Min) (site)))
| Heap.Max -> ((min_max (machine) (arguments) (Max) (site)))
| Heap.Keys -> ((object_listing (machine) (arguments) ((Heap.Keys : Heap.view)) (site)))
| Heap.Values -> ((object_listing (machine) (arguments) ((Heap.Values : Heap.view)) (site)))
| Heap.Entries -> ((object_listing (machine) (arguments) ((Heap.Entries : Heap.view)) (site)))
(* String() is "", String(undefined) is "undefined". *)
| Heap.String_of when not (Builtin_arguments.is_given arguments 0) -> (({ machine = machine; value = Heap.Text (Text_value.empty) } : Value_rules.got))
| Heap.String_of -> ((match (Value_rules.text_of ((machine : Value_rules.machine).store) (Builtin_arguments.at arguments 0)) with
| Ok (phrase) -> (({ machine = machine; value = Heap.Text ((Text_value.of_string (phrase))) } : Value_rules.got))
| Error (Run_status.Unsupported (why)) -> ((Value_rules.fault_got (machine) (((why) ^ ((Value_rules.line_note (site)))))))))
(* Number() is 0; Number(s) is StringToNumber (vm/string_to_number.mli). An
   object's number calls its valueOf or toString, which the VM doesn't. *)
| Heap.Number_of when not (Builtin_arguments.is_given arguments 0) -> (({ machine = machine; value = Heap.Number (0.0) } : Value_rules.got))
| Heap.Number_of -> ((match (Builtin_arguments.at arguments 0) with
| Heap.Number (x) -> (({ machine = machine; value = Heap.Number (x) } : Value_rules.got))
| Heap.Text (text) -> (({ machine = machine; value = Heap.Number ((String_to_number.of_text ((Text_value.to_string (text))))) } : Value_rules.got))
| Heap.Boolean (b) -> (({ machine = machine; value = Heap.Number ((if b then 1.0 else 0.0)) } : Value_rules.got))
| Heap.Null -> (({ machine = machine; value = Heap.Number (0.0) } : Value_rules.got))
| Heap.Undefined -> (({ machine = machine; value = Heap.Number (Float.nan) } : Value_rules.got))
| Heap.Reference (_) -> ((Value_rules.fault_got (machine) (("unsupported: Number of an object" ^ ((Value_rules.line_note (site)))))))))
| Heap.From_char_code -> (begin
let bytes = ref (Rlist.empty) in
let ok = ref (true) in
Rlist.iter (Builtin_arguments.to_values arguments) (fun argument ->
begin
(match argument with
| Heap.Number (code) when (((F64.is_gte (code) (0.0))) && ((((F64.is_lt (code) (128.0))) && ((F64.is_eq ((F64.div_trunc_by (code) (1.0))) (code)))))) -> (begin
bytes := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 370) *)
(Rlist.append (!bytes) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 370) *)
(match (F64.to_u8_try (code)) with Ok value -> value | Error _ -> 0)));
()
end)
| _ -> (begin
ok := false;
()
end))
end);
(if !ok then (begin
({ machine = machine; value = Heap.Text ((Text_value.of_string (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 380) *)
(match (Rstr.from_utf8 (!bytes)) with Ok value -> value | Error _ -> (Crash.crash "BuiltinRules.native_called: ASCII bytes"))))) } : Value_rules.got)
end)
else (begin
(Value_rules.fault_got (machine) (("unsupported: String.fromCharCode of anything but ASCII codes" ^ ((Value_rules.line_note (site))))))
end))
end)
| Heap.Is_array -> ((match (Builtin_arguments.at arguments 0) with
| Heap.Reference (id) -> ((match (Heap_store.cell ((machine : Value_rules.machine).store) (id)) with
| Heap.Array (_) -> (({ machine = machine; value = Heap.Boolean (true) } : Value_rules.got))
| _ -> (({ machine = machine; value = Heap.Boolean (false) } : Value_rules.got))))
| _ -> (({ machine = machine; value = Heap.Boolean (false) } : Value_rules.got))))
| Heap.Is_integer -> ((match (Builtin_arguments.number_at arguments 0) with
| Some (x) -> (({ machine = machine; value = Heap.Boolean ((((not ((F64.is_nan (x))))) && ((((not ((F64.is_infinite (x))))) && ((F64.is_eq ((F64.div_trunc_by (x) (1.0))) (x))))))) } : Value_rules.got))
| _ -> (({ machine = machine; value = Heap.Boolean (false) } : Value_rules.got))))
| Heap.Make_error (name) -> ((Value_rules.fault_got (machine) (("unsupported: calling `" ^ ((Heap.error_name_text (name))) ^ "` without `new`" ^ ((Value_rules.line_note (site)))))))
| Heap.Array_from when (not ((is_mapped (arguments)))) -> (begin
let ({ machine = walked; listed = listed; _ } : array_from_values_result) = (array_from_values (machine) (
(Builtin_arguments.at arguments 0))) in
(match listed with
| Ok (values) -> ((Value_rules.alloc (walked) (Heap.array_of (values))))
| Error (Run_status.Unsupported (why)) -> ((Value_rules.fault_got (walked) (((why) ^ ((Value_rules.line_note (site))))))))
end)
| Heap.Array_of -> ((Value_rules.alloc (machine) (Heap.array_of ((Builtin_arguments.to_values arguments)))))
| (Heap.Make_map | Heap.Make_set) -> ((Value_rules.error_got (machine) (Heap.Type_error) (("Constructor " ^ ((Heap.native_name (native))) ^ " requires 'new'")) (site)))
| (Heap.Array_from | Heap.Log | Heap.Paint (_) | Heap.Move (_) | Heap.Sense (_) | Heap.Timing (_) | Heap.On_click | Heap.On_collect) -> ((Crash.crash "BuiltinRules.native_called: the VM runs a builtin that makes an effect or calls back itself")))

let canvas_natives : Heap.native Rlist.t = (Rlist.of_list [ Heap.Paint (Heap.Background); Heap.Paint (Heap.Fill); Heap.Paint (Heap.No_fill); Heap.Paint (Heap.Stroke); Heap.Paint (Heap.No_stroke); Heap.Paint (Heap.Line); Heap.Paint (Heap.Rect); Heap.Paint (Heap.Circle); Heap.Paint (Heap.Ellipse); Heap.Paint (Heap.Polygon); Heap.Paint (Heap.Words); Heap.Move (Heap.Forward); Heap.Move (Heap.Back); Heap.Move (Heap.Turn); Heap.Move (Heap.Pen_up); Heap.Move (Heap.Pen_down); Heap.Move (Heap.Goto); Heap.Sense (Heap.Mouse_x); Heap.Sense (Heap.Mouse_y); Heap.Sense (Heap.Key_is_down); Heap.On_click; Heap.On_collect ])

(* port-suspect 4 long-function: 127 lines (Roc line 450) *)
let globals (store : Heap_store.t) (library : Ast.library) : globals_result =
begin
let s = ref (({ store = store; status = Run_status.running } : Value_rules.machine)) in
let log = (Value_rules.alloc (!s) (Heap.Builtin (Heap.Log, Heap.Properties.created ()))) in
s := (log : Value_rules.got).machine;
let console = (Value_rules.alloc (!s) (Heap.Namespace ("console", Heap.Properties.of_list (Rlist.of_list [ ({ key = "log"; value = (log : Value_rules.got).value } : Heap.property) ])))) in
s := (console : Value_rules.got).machine;
let math_properties = ref ((Rlist.of_list [ ({ key = "PI"; value = Heap.Number (3.141592653589793) } : Heap.property); ({ key = "E"; value = Heap.Number (2.718281828459045) } : Heap.property) ])) in
Rlist.iter ((Rlist.of_list [ Heap.Floor; Heap.Ceil; Heap.Round; Heap.Trunc; Heap.Abs; Heap.Sign; Heap.Sqrt; Heap.Pow; Heap.Min; Heap.Max; Heap.Sin; Heap.Cos; Heap.Tan; Heap.Atan; Heap.Fround; Heap.Imul ])) (fun native ->
begin
let made = (Value_rules.alloc (!s) (Heap.Builtin (native, Heap.Properties.created ()))) in
s := (made : Value_rules.got).machine;
math_properties := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 479) *)
(Rlist.append (!math_properties) (({ key = (Heap.native_name (native)); value = (made : Value_rules.got).value } : Heap.property)));
()
end);
let math_object = (Value_rules.alloc (!s) (Heap.Namespace ("Math", Heap.Properties.of_list !math_properties))) in
s := (math_object : Value_rules.got).machine;
let object_properties = ref (Rlist.empty) in
Rlist.iter ((Rlist.of_list [ (Heap.Keys : Heap.native); (Heap.Values : Heap.native); (Heap.Entries : Heap.native) ])) (fun native ->
begin
let made = (Value_rules.alloc (!s) (Heap.Builtin (native, Heap.Properties.created ()))) in
s := (made : Value_rules.got).machine;
object_properties := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 490) *)
(Rlist.append (!object_properties) (({ key = (Heap.native_name (native)); value = (made : Value_rules.got).value } : Heap.property)));
()
end);

(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 495) *)
let object_ = (Value_rules.alloc (!s) (Heap.Namespace ("Object", Heap.Properties.of_list !object_properties))) in
s := (object_ : Value_rules.got).machine;
let from_char_code = (Value_rules.alloc (!s) (Heap.Builtin (Heap.From_char_code, Heap.Properties.created ()))) in
s := (from_char_code : Value_rules.got).machine;
let string = (Value_rules.alloc (!s) (Heap.Builtin (Heap.String_of, Heap.Properties.of_list (Rlist.of_list [ ({ key = "fromCharCode"; value = (from_char_code : Value_rules.got).value } : Heap.property) ])))) in
s := (string : Value_rules.got).machine;
let array_properties = ref (Rlist.empty) in
Rlist.iter ((Rlist.of_list [ Heap.Is_array; Heap.Array_from; Heap.Array_of ])) (fun native ->
begin
let made = (Value_rules.alloc (!s) (Heap.Builtin (native, Heap.Properties.created ()))) in
s := (made : Value_rules.got).machine;
array_properties := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 508) *)
(Rlist.append (!array_properties) (({ key = (Heap.native_name (native)); value = (made : Value_rules.got).value } : Heap.property)));
()
end);
let array = (Value_rules.alloc (!s) (Heap.Namespace ("Array", Heap.Properties.of_list !array_properties))) in
s := (array : Value_rules.got).machine;
let is_integer = (Value_rules.alloc (!s) (Heap.Builtin (Heap.Is_integer, Heap.Properties.created ()))) in
s := (is_integer : Value_rules.got).machine;
let number = (Value_rules.alloc (!s) (Heap.Builtin (Heap.Number_of, Heap.Properties.of_list (Rlist.of_list [ ({ key = "isInteger"; value = (is_integer : Value_rules.got).value } : Heap.property); ({ key = "MAX_SAFE_INTEGER"; value = Heap.Number (9007199254740991.0) } : Heap.property) ])))) in
s := (number : Value_rules.got).machine;
let made' = ref ((let evaluated_7 = ({ name = "NaN"; value = Heap.Number ((F64.div_by (0.0) (0.0))) } : globals_name_value) in
let evaluated_8 = ({ name = "Infinity"; value = Heap.Number ((F64.div_by (1.0) (0.0))) } : globals_name_value) in
(Rlist.of_list [ ({ name = "console"; value = (console : Value_rules.got).value } : globals_name_value); ({ name = "Math"; value = (math_object : Value_rules.got).value } : globals_name_value); ({ name = "Object"; value = (object_ : Value_rules.got).value } : globals_name_value); ({ name = "String"; value = (string : Value_rules.got).value } : globals_name_value); ({ name = "Array"; value = (array : Value_rules.got).value } : globals_name_value); ({ name = "Number"; value = (number : Value_rules.got).value } : globals_name_value); evaluated_7; evaluated_8 ]))) in
Rlist.iter ((Rlist.of_list [ Heap.Timing (Heap.Set_timeout); Heap.Timing (Heap.Set_interval); Heap.Timing (Heap.Clear_timeout); Heap.Timing (Heap.Clear_interval) ])) (fun native ->
begin
let timer_builtin = (Value_rules.alloc (!s) (Heap.Builtin (native, Heap.Properties.created ()))) in
s := (timer_builtin : Value_rules.got).machine;
made' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 546) *)
(Rlist.append (!made') (({ name = (Heap.native_name (native)); value = (timer_builtin : Value_rules.got).value } : globals_name_value)));
()
end);
Rlist.iter ((Rlist.of_list [ Heap.Plain_error; Heap.Type_error; Heap.Range_error; Heap.Reference_error; Heap.Syntax_error ])) (fun name ->
begin
let maker = (Value_rules.alloc (!s) (Heap.Builtin (Heap.Make_error (name), Heap.Properties.created ()))) in
s := (maker : Value_rules.got).machine;
made' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 551) *)
(Rlist.append (!made') (({ name = (Heap.error_name_text (name)); value = (maker : Value_rules.got).value } : globals_name_value)));
()
end);
Rlist.iter ((Rlist.of_list [ Heap.Make_map; Heap.Make_set ])) (fun native ->
begin
let maker = (Value_rules.alloc (!s) (Heap.Builtin (native, Heap.Properties.created ()))) in
s := (maker : Value_rules.got).machine;
made' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 556) *)
(Rlist.append (!made') (({ name = (Heap.native_name (native)); value = (maker : Value_rules.got).value } : globals_name_value)));
()
end);
(match library with
| Ast.Core -> (())
| Ast.Canvas -> (begin
Rlist.iter (canvas_natives) (fun native ->
begin
let canvas_builtin = (Value_rules.alloc (!s) (Heap.Builtin (native, Heap.Properties.created ()))) in
s := (canvas_builtin : Value_rules.got).machine;
made' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 564) *)
(Rlist.append (!made') (({ name = (Heap.native_name (native)); value = (canvas_builtin : Value_rules.got).value } : globals_name_value)));
()
end);
()
end));
let made = !made' in
let values = (Rlist.map ((Rlist.of_list (Ast.global_names (library)))) ((fun name ->
(
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 573) *)
(match (Rlist.find_first (made) ((fun g ->
(Rstr.is_eq ((g).name) (name))))) with Ok value -> value | Error _ -> (Crash.crash "BuiltinRules.globals: a builtin Ast.global_names names"))).value))) in
({ store = (!s : Value_rules.machine).store; values = values } : globals_result)
end
