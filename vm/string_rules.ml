(* Cut over from the transpiler's output for js/roc/StringRules.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type side = Pad_start | Pad_end

type ascii_trimmed_at_argument = 
(* port-suspect 2 anonymous-union-type: named for the union ascii_trimmed_at takes as argument (Roc line 338) *)
Start | End | Both

type sliced_text_argument = 
(* port-suspect 2 anonymous-record-type: named for the record sliced_text takes as argument (Roc line 356) *)
{ 
(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 356) *)
from : int; 
(* port-suspect 1 bare-preposition-name: to_ is a preposition alone (Roc line 356) *)
to_ : int }

type text_method_of_limited_unlimited = 
(* port-suspect 2 anonymous-union-type: named for the union text_method_of builds (Roc line 214) *)
int option

let positional_methods : Rstr.t Rlist.t = (Rlist.of_list [ "charAt"; "charCodeAt"; "slice"; "substring"; "indexOf"; "lastIndexOf"; "at"; "toUpperCase"; "toLowerCase"; "trim"; "trimStart"; "trimEnd" ])

let is_empty_text_first (arguments : Heap.value Rlist.t) : bool =
(match (Rlist.first (arguments)) with
| Ok (Heap.Text (text)) -> ((Rstr.is_empty ((Text_value.to_string (text)))))
| _ -> (false))

let numbered_arguments (name : Rstr.t) : int Rlist.t =
(match name with
| ("charAt" | "charCodeAt" | "at") -> ((Rlist.of_list [ 0 ]))
| ("slice" | "substring") -> ((Rlist.of_list [ 0; 1 ]))
| ("indexOf" | "includes") -> ((Rlist.of_list [ 1 ]))
| _ -> (Rlist.empty))

let is_space_at (bytes : int Rlist.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 372) *)
at : int) : bool =
begin
let byte = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 373) *)
(match (Rlist.get (bytes) (at)) with Ok value -> value | Error _ -> (Crash.crash "StringRules.is_space_at: inside the text")) in
(((U8.is_eq (byte) (32 (* ' ' *)))) || ((((U8.is_eq (byte) (9 (* '\t' *)))) || ((((U8.is_eq (byte) (10 (* '\n' *)))) || ((((U8.is_eq (byte) (13 (* '\r' *)))) || ((((U8.is_eq (byte) (11))) || ((U8.is_eq (byte) (12))))))))))))
end

let ascii_trimmed_at (text : Rstr.t) (ends : ascii_trimmed_at_argument) : Rstr.t =
begin
let bytes = (Rstr.to_utf8 (text)) in
let from = (0) in
let rec loop_1 from =
(if ((((ends) <> (End))) && ((((U64.is_lt (from) ((Rlist.len (bytes))))) && ((is_space_at (bytes) (from)))))) then (begin
let from = ((from) + (1)) in
(loop_1 (from))
end)
else (let to_ = ((Rlist.len (bytes))) in
let rec loop_2 to_ =
(if ((((ends) <> (Start))) && ((((U64.is_gt (to_) (from))) && ((is_space_at (bytes) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 346) *)
(U64.minus (to_) (1)))))))) then (begin
let to_ = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 347) *)
(U64.minus (to_) (1)) in
(loop_2 (to_))
end)
else (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 349) *)
(match (Rstr.from_utf8 ((Rlist.sublist (bytes) ~start:(from) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 350) *)
(U64.minus (to_) (from)))))) with Ok value -> value | Error _ -> (Crash.crash "StringRules.ascii_trimmed: an ASCII cut"))))
in
loop_2 to_))
in
loop_1 from
end

let ascii_trimmed (text : Rstr.t) : Rstr.t =
(ascii_trimmed_at (text) (Both))

let clamped_index (subject : Heap.value) (count : int) : int =
(match subject with
| Heap.Number (x) -> ((if (((F64.is_nan (x))) || ((F64.is_lte (x) (0.0)))) then (begin
0
end)
else ((if (F64.is_gte (x) ((U64.to_f64 (count)))) then (begin
count
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 313) *)
(match (F64.to_u64_try ((F64.div_trunc_by (x) (1.0)))) with Ok value -> value | Error _ -> 0)
end)))))
| _ -> (0))

let sliced_text (bytes : int Rlist.t) ~from:(
(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 357) *)
from) ~to_:(
(* port-suspect 1 keyword-rename: to is an OCaml keyword (Roc line 357) *)

(* port-suspect 1 bare-preposition-name: to_ is a preposition alone (Roc line 357) *)
to_) : Heap.value =
(if (U64.is_gt (to_) (from)) then (begin
Heap.Text ((Text_value.of_string (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 360) *)
(match (Rstr.from_utf8 ((Rlist.sublist (bytes) ~start:(from) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 361) *)
(U64.minus (to_) (from)))))) with Ok value -> value | Error _ -> (Crash.crash "StringRules.sliced_text: an ASCII cut")))))
end)
else (begin
Heap.Text (Text_value.empty)
end))

let text_index_from (text : Rstr.t) (phrase : Rstr.t) (
(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 266) *)
from : int) : float =
begin
let text_bytes = (Rstr.to_utf8 (text)) in
let phrase_bytes = (Rstr.to_utf8 (phrase)) in
(if (U64.is_gt ((Rlist.len (phrase_bytes))) ((Rlist.len (text_bytes)))) then (begin
-1.0
end)
else (begin
let i = (from) in
let found = ref (-1.0) in
let rec loop_1 i =
(if (((F64.is_lt (!found) (0.0))) && ((U64.is_lte ((U64.plus (i) ((Rlist.len (phrase_bytes))))) ((Rlist.len (text_bytes)))))) then (begin
(if ((Rlist.equal ~eq:U8.is_eq) ((Rlist.sublist (text_bytes) ~start:(i) ~len:((Rlist.len (phrase_bytes))))) (phrase_bytes)) then (begin
found := (U64.to_f64 (i));
()
end));
let i = (U64.plus (i) (1)) in
(loop_1 (i))
end)
else (!found))
in
loop_1 i
end))
end

let text_last_index (text : Rstr.t) (phrase : Rstr.t) : float =
begin
let text_bytes = (Rstr.to_utf8 (text)) in
let phrase_bytes = (Rstr.to_utf8 (phrase)) in
(if (U64.is_gt ((Rlist.len (phrase_bytes))) ((Rlist.len (text_bytes)))) then (begin
-1.0
end)
else (begin
let i = ((U64.plus (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 292) *)
(U64.minus ((Rlist.len (text_bytes))) ((Rlist.len (phrase_bytes))))) (1))) in
let found = ref (-1.0) in
let rec loop_1 i =
(if (((F64.is_lt (!found) (0.0))) && ((U64.is_gt (i) (0)))) then (begin
let i = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 295) *)
(U64.minus (i) (1)) in
(if ((Rlist.equal ~eq:U8.is_eq) ((Rlist.sublist (text_bytes) ~start:(i) ~len:((Rlist.len (phrase_bytes))))) (phrase_bytes)) then (begin
found := (U64.to_f64 (i));
()
end));
(loop_1 (i))
end)
else (!found))
in
loop_1 i
end))
end

let text_padded (machine : Value_rules.machine) (text_value : Text_value.t) (arguments : Heap.value Rlist.t) (side : side) (site : Lexer.source_position) : Value_rules.got =
begin
let fill_given = (match (Rlist.get (arguments) (1)) with
| Ok (Heap.Text (given)) -> (Some (given))
| Error (Out_of_bounds) -> (Some ((Text_value.of_ascii_byte (32 (* ' ' *)))))
| _ -> (None)) in
(match ((Rlist.first (arguments)), fill_given) with
| (Ok (Heap.Number (wanted)), Some (pad_value)) when (((Text_value.is_ascii (text_value))) && ((((Text_value.is_ascii (pad_value))) && ((((F64.is_eq ((F64.div_trunc_by (wanted) (1.0))) (wanted))) && ((F64.is_lt (wanted) (100000000.0)))))))) -> (begin
let text = (Text_value.to_string (text_value)) in
let pad_text = (Text_value.to_string (pad_value)) in
let count = (Rstr.count_utf8_bytes (text)) in
let target = (if (F64.is_lt (wanted) (0.0)) then (begin
0
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 400) *)
(match (F64.to_u64_try (wanted)) with Ok value -> value | Error _ -> 0)
end)) in
(if (((U64.is_lte (target) (count))) || ((Rstr.is_empty (pad_text)))) then (begin
({ machine = machine; value = Heap.Text ((Text_value.of_string (text))) } : Value_rules.got)
end)
else (begin
let need = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 405) *)
(U64.minus (target) (count)) in
let fill_bytes = (Rstr.to_utf8 (pad_text)) in
let copies = (U64.plus ((U64.div_trunc_by (need) ((Rlist.len (fill_bytes))))) (1)) in
let pad = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 408) *)
(match (Rstr.from_utf8 ((Rlist.sublist ((Rstr.to_utf8 ((Rstr.repeat (pad_text) (copies))))) ~start:(0) ~len:(need)))) with Ok value -> value | Error _ -> (Crash.crash "StringRules.text_padded: an ASCII cut")) in
(match side with
| Pad_start -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((Rstr.concat (pad) (text))))) } : Value_rules.got))
| Pad_end -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((Rstr.concat (text) (pad))))) } : Value_rules.got)))
end))
end)
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `padStart` or `padEnd` other than to a whole length with ASCII text" ^ ((Value_rules.line_note (site))))))))
end

let text_replaced_once (text : Rstr.t) (phrase : Rstr.t) (replacement : Rstr.t) : Rstr.t =
begin
let found = (text_index_from (text) (phrase) (0)) in
(if (F64.is_lt (found) (0.0)) then (begin
text
end)
else (begin
let bytes = (Rstr.to_utf8 (text)) in

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 326) *)
let at = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 326) *)
(match (F64.to_u64_try (found)) with Ok value -> value | Error _ -> 0) in

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 327) *)
let before = (Rlist.sublist (bytes) ~start:(0) ~len:(at)) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 328) *)
let after = (Rlist.drop_first (bytes) ((U64.plus (at) ((Rstr.count_utf8_bytes (phrase)))))) in

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 329) *)
(match (Rstr.from_utf8 ((Rlist.concat ((Rlist.concat (before) ((Rstr.to_utf8 (replacement))))) (after)))) with Ok value -> value | Error _ -> (Crash.crash "StringRules.text_replaced_once: whole characters around a whole phrase"))
end))
end

(* port-suspect 4 long-function: 191 lines (Roc line 71) *)
let text_method_of (machine : Value_rules.machine) (text_value : Text_value.t) (text : Rstr.t) (name : Rstr.t) (arguments : Heap.value Rlist.t) (site : Lexer.source_position) : Value_rules.got =
begin
let text_argument = (fun position ->
(match (Rlist.get (arguments) (position)) with
| Ok (Heap.Text (phrase)) -> (Some ((Text_value.to_string (phrase))))
| _ -> (None))) in
let count = (Text_value.length_in_bytes (text_value)) in
let place_of = (fun given ->
(match given with
| Heap.Number (x) -> ((if (((F64.is_nan (x))) || ((((F64.is_gt (x) (-1.0))) && ((F64.is_lt (x) (1.0)))))) then (begin
Some (0)
end)
else ((if (((F64.is_lt (x) (0.0))) || ((F64.is_gte (x) ((U64.to_f64 (count)))))) then (begin
None
end)
else (begin
Some (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 88) *)
(match (F64.to_u64_try ((F64.div_trunc_by (x) (1.0)))) with Ok value -> value | Error _ -> count))
end)))))
| _ -> (Some (0)))) in
(match name with
| "charAt" -> ((match (place_of (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 93) *)
(match (Rlist.first (arguments)) with Ok value -> value | Error _ -> Heap.Undefined))) with
| Some (position) -> (begin
let got = (Value_rules.char_at (machine) (text_value) (position) (site)) in
(match (got : Value_rules.got).value with
| Heap.Undefined -> (({ machine = machine; value = Heap.Text (Text_value.empty) } : Value_rules.got))
| _ -> (got))
end)
| None -> (({ machine = machine; value = Heap.Text (Text_value.empty) } : Value_rules.got))))
| "charCodeAt" -> ((match (place_of (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 103) *)
(match (Rlist.first (arguments)) with Ok value -> value | Error _ -> Heap.Undefined))) with
| Some (position) when position < count -> (({ machine = machine; value = Heap.Number ((U8.to_f64 ((Text_value.byte_at (text_value) (position))))) } : Value_rules.got))
| Some (_) -> (({ machine = machine; value = Heap.Number ((F64.div_by (0.0) (0.0))) } : Value_rules.got))
| None -> (({ machine = machine; value = Heap.Number ((F64.div_by (0.0) (0.0))) } : Value_rules.got))))
| "slice" -> (begin

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 111) *)
let from = (Value_rules.relative_index (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 111) *)
(match (Rlist.get (arguments) (0)) with Ok value -> value | Error _ -> Heap.Undefined)) (count) (0)) in

(* port-suspect 1 keyword-rename: to is an OCaml keyword (Roc line 112) *)

(* port-suspect 1 bare-preposition-name: to_ is a preposition alone (Roc line 112) *)
let to_ = (Value_rules.relative_index (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 112) *)
(match (Rlist.get (arguments) (1)) with Ok value -> value | Error _ -> Heap.Undefined)) (count) (count)) in
({ machine = machine; value = (sliced_text ((Rstr.to_utf8 (text))) ~from:(from) ~to_:(to_)) } : Value_rules.got)
end)
| "substring" -> (begin
let clamp = (fun subject otherwise ->
(match subject with
| Heap.Number (x) -> ((if (((F64.is_nan (x))) || ((F64.is_lt (x) (0.0)))) then (begin
0
end)
else ((if (F64.is_gte (x) ((U64.to_f64 (count)))) then (begin
count
end)
else (begin

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 122) *)
(match (F64.to_u64_try ((F64.div_trunc_by (x) (1.0)))) with Ok value -> value | Error _ -> 0)
end)))))
| _ -> (otherwise))) in
let one_end = (clamp (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 126) *)
(match (Rlist.get (arguments) (0)) with Ok value -> value | Error _ -> Heap.Undefined)) (0)) in
let other_end = (clamp (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 127) *)
(match (Rlist.get (arguments) (1)) with Ok value -> value | Error _ -> Heap.Undefined)) (count)) in
({ machine = machine; value = (let evaluated_2 = (U64.min (one_end) (other_end)) in
let evaluated_3 = (U64.max (one_end) (other_end)) in
(sliced_text ((Rstr.to_utf8 (text))) ~from:(evaluated_2) ~to_:(evaluated_3))) } : Value_rules.got)
end)
| "indexOf" -> ((match (text_argument (0)) with
| Some (phrase) -> (begin

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 138) *)
let from = (clamped_index (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 138) *)
(match (Rlist.get (arguments) (1)) with Ok value -> value | Error _ -> Heap.Undefined)) (count)) in
({ machine = machine; value = Heap.Number ((text_index_from (text) (phrase) (from))) } : Value_rules.got)
end)
| None -> ((Value_rules.fault_got (machine) (("unsupported: `indexOf` of anything but a string" ^ ((Value_rules.line_note (site)))))))))
| "lastIndexOf" -> ((match ((text_argument (0)), (Rlist.len (arguments))) with
| (Some (phrase), 1) -> (({ machine = machine; value = Heap.Number ((text_last_index (text) (phrase))) } : Value_rules.got))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `lastIndexOf` of anything but a string, or from a position" ^ ((Value_rules.line_note (site)))))))))
| "includes" -> ((match (text_argument (0)) with
| Some (phrase) -> (begin

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 155) *)
let from = (clamped_index (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 155) *)
(match (Rlist.get (arguments) (1)) with Ok value -> value | Error _ -> Heap.Undefined)) (count)) in
({ machine = machine; value = Heap.Boolean ((F64.is_gte ((text_index_from (text) (phrase) (from))) (0.0))) } : Value_rules.got)
end)
| None -> ((Value_rules.fault_got (machine) (("unsupported: `includes` of anything but a string" ^ ((Value_rules.line_note (site)))))))))
| "startsWith" -> ((match ((text_argument (0)), (Rlist.len (arguments))) with
| (Some (phrase), 1) -> (({ machine = machine; value = Heap.Boolean ((Rstr.starts_with (text) (phrase))) } : Value_rules.got))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `startsWith` of anything but a string, or from a position" ^ ((Value_rules.line_note (site)))))))))
| "endsWith" -> ((match ((text_argument (0)), (Rlist.len (arguments))) with
| (Some (phrase), 1) -> (({ machine = machine; value = Heap.Boolean ((Rstr.ends_with (text) (phrase))) } : Value_rules.got))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `endsWith` of anything but a string, or to a position" ^ ((Value_rules.line_note (site)))))))))
| "at" -> ((match (Value_rules.at_index (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 177) *)
(match (Rlist.first (arguments)) with Ok value -> value | Error _ -> Heap.Undefined)) (count)) with
| Ok (position) -> (({ machine = machine; value = (sliced_text ((Rstr.to_utf8 (text))) ~from:(position) ~to_:((U64.plus (position) (1)))) } : Value_rules.got))
| Error (Value_rules.Out_of_range) -> (({ machine = machine; value = Heap.Undefined } : Value_rules.got))))
| "trimStart" -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((ascii_trimmed_at (text) (Start))))) } : Value_rules.got))
| "trimEnd" -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((ascii_trimmed_at (text) (End))))) } : Value_rules.got))
| ("replace" | "replaceAll") -> ((match (let evaluated_1 = (text_argument (0)) in
let evaluated_2 = (text_argument (1)) in
(evaluated_1, evaluated_2)) with
| (Some (phrase), Some (replacement)) when (((not ((Rstr.contains (replacement) ("$"))))) && ((((Rstr.is_eq (name) ("replace"))) || ((not ((Rstr.is_empty (phrase)))))))) -> (begin
let replaced = (if (Rstr.is_eq (name) ("replaceAll")) then (begin
(Rstr.join_with ((Rstr.split_on (text) (phrase))) (replacement))
end)
else (begin
(text_replaced_once (text) (phrase) (replacement))
end)) in
({ machine = machine; value = Heap.Text ((Text_value.of_string (replaced))) } : Value_rules.got)
end)
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `" ^ (name) ^ "` but of a string by a string without `$`, or `replaceAll` of the empty string" ^ ((Value_rules.line_note (site)))))))))
| "toUpperCase" -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((Rstr.with_ascii_uppercased (text))))) } : Value_rules.got))
| "toLowerCase" -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((Rstr.with_ascii_lowercased (text))))) } : Value_rules.got))
| "trim" -> (({ machine = machine; value = Heap.Text ((Text_value.of_string ((ascii_trimmed (text))))) } : Value_rules.got))
| "repeat" -> ((match (Rlist.first (arguments)) with
| Ok (Heap.Number (times)) when (((F64.is_gte (times) (0.0))) && ((((F64.is_eq ((F64.div_trunc_by (times) (1.0))) (times))) && ((F64.is_lt (times) (100000000.0)))))) -> (begin
({ machine = machine; value = Heap.Text ((Text_value.of_string ((Rstr.repeat (text) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 205) *)
(match (F64.to_u64_try (times)) with Ok value -> value | Error _ -> 0)))))) } : Value_rules.got)
end)
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `repeat` of anything but a whole number of times" ^ ((Value_rules.line_note (site)))))))))
| "split" -> (begin
let limit = (match (Rlist.get (arguments) (1)) with
| Ok (Heap.Number (most)) when (((F64.is_gte (most) (0.0))) && ((F64.is_eq ((F64.div_trunc_by (most) (1.0))) (most)))) -> (Some (Some (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 214) *)
(match (F64.to_u64_try (most)) with Ok value -> value | Error _ -> 0))))
| (Ok (Heap.Undefined) | Error (Out_of_bounds)) -> (Some (None))
| _ -> (None)) in
let pieces = (match (text_argument (0)) with
| Some ("") -> (Some ((Value_rules.characters (text))))
| Some (phrase) -> (Some ((Rstr.split_on (text) (phrase))))
| None -> (None)) in
(match (pieces, limit) with
| (Some (all), Some (None)) -> ((Value_rules.alloc (machine) (Heap.Array ((Rlist.map (all) ((fun piece ->
Heap.Text ((Text_value.of_string (piece))))))))))
| (Some (all), Some (Some (most))) -> ((Value_rules.alloc (machine) (Heap.Array ((Rlist.map ((Rlist.take_first (all) (most))) ((fun piece ->
Heap.Text ((Text_value.of_string (piece))))))))))
| _ -> ((Value_rules.fault_got (machine) (("unsupported: `split` by anything but a string, or to a limit that is not a whole number" ^ ((Value_rules.line_note (site))))))))
end)
| "padStart" -> ((text_padded (machine) (text_value) (arguments) (Pad_start) (site)))
| "padEnd" -> ((text_padded (machine) (text_value) (arguments) (Pad_end) (site)))
| "concat" -> (begin
let out = ref (text) in
let why' = ref ("") in
Rlist.iter (arguments) (fun argument ->
begin
(match (Value_rules.text_of ((machine : Value_rules.machine).cells) (argument)) with
| Ok (phrase) -> (begin
out := (Rstr.concat (!out) (phrase));
()
end)
| Error (Inspect.Unsupported (why)) -> (begin
why' := why;
()
end))
end);
(if (Rstr.is_eq (!why') ("")) then (begin
({ machine = machine; value = Heap.Text ((Text_value.of_string (!out))) } : Value_rules.got)
end)
else (begin
(Value_rules.fault_got (machine) (((!why') ^ ((Value_rules.line_note (site))))))
end))
end)
| _ -> ((Value_rules.fault_got (machine) (("unsupported: the string method `" ^ (name) ^ "`" ^ ((Value_rules.line_note (site))))))))
end

let text_method (machine : Value_rules.machine) (text_value : Text_value.t) (name : Rstr.t) (arguments : Heap.value Rlist.t) (site : Lexer.source_position) : Value_rules.got =
let text = (Text_value.to_string (text_value)) in
(if (((Rlist.contains ~eq:Rstr.is_eq (positional_methods) (name))) && ((not ((Text_value.is_ascii (text_value)))))) then (begin
(Value_rules.fault_got (machine) (("unsupported: `" ^ (name) ^ "` on a string with non-ASCII text" ^ ((Value_rules.line_note (site))))))
end)
else ((if (((Rstr.is_eq (name) ("split"))) && ((((is_empty_text_first (arguments))) && ((not ((Text_value.is_ascii (text_value)))))))) then (begin
(Value_rules.fault_got (machine) (("unsupported: `split` into characters of a string with non-ASCII text" ^ ((Value_rules.line_note (site))))))
end)
else (begin
let places = (numbered_arguments (name)) in
(match (Value_rules.numbered_places (arguments) (places)) with
| Some (numbered) -> ((text_method_of (machine) (text_value) (text) (name) (numbered) (site)))
| None -> (begin
let why = (Value_rules.unnumbered_why (name) (site)) in
(Value_rules.fault_got (machine) (why))
end))
end))))
