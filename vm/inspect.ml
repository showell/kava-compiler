(* Cut over from the transpiler's output for js/roc/Inspect.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type context = { store : Heap_store.t; indent : int; depth_now : int; seen : int Rlist.t }

type formatted = { text : Rstr.t; depth_now : int }

type shown = (formatted, Run_status.refusal) result

type collection = { id : int; name : Rstr.t; table : Heap.table; pairs : bool }

(* An array's kind carries its first 101 items at most: enough to tell a
   longer array, and every item a line of entries shows. *)
type kind = Array_kind of Heap.value Rlist.t | Object_kind

type entries = { pieces : Rstr.t Rlist.t; open_ : Rstr.t; close : Rstr.t; kind : kind }

type index_of_key_error = 
(* port-suspect 2 anonymous-union-type: named for the union index_of_key takes as error (Roc line 385) *)
Not_index

type properties_in_key_order_index_prop = 
(* port-suspect 2 anonymous-record-type: named for the record properties_in_key_order builds (Roc line 364) *)
{ index : float; prop : Heap.property }

type properties_in_key_order_after_before_same = 
(* port-suspect 2 anonymous-union-type: named for the union properties_in_key_order builds (Roc line 373) *)
After | Before | Same

let break_length : int = 80

let has_format_directive (text : Rstr.t) : bool =
begin
let bytes = (Rstr.to_utf8 (text)) in
let i = (0) in
let found = ref (false) in
let rec loop_1 i =
(if (U64.is_lt (((i) + (1))) ((Rlist.len (bytes)))) then (begin
(if (((U8.is_eq (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 60) *)
(match (Rlist.get (bytes) (i)) with Ok value -> value | Error _ -> (Crash.crash "Inspect.has_format_directive: inside the text"))) (37 (* '%' *)))) && ((Rlist.contains ~eq:U8.is_eq ((Rlist.of_list [ 115 (* 's' *); 100 (* 'd' *); 105 (* 'i' *); 102 (* 'f' *); 106 (* 'j' *); 111 (* 'o' *); 79 (* 'O' *); 99 (* 'c' *); 37 (* '%' *) ])) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 70) *)
(match (Rlist.get (bytes) (((i) + (1)))) with Ok value -> value | Error _ -> (Crash.crash "Inspect.has_format_directive: inside the text")))))) then (begin
found := true;
()
end));
let i = ((i) + (1)) in
(loop_1 (i))
end)
else (!found))
in
loop_1 i
end

let width (text : Rstr.t) : int =
(Rlist.fold ((Rstr.to_utf8 (text))) (0) ((fun counted byte ->
(if (U8.is_gte (byte) (0xF0)) then (begin
(U64.plus (counted) (2))
end)
else ((if (((U8.is_gte (byte) (0x80))) && ((U8.is_lt (byte) (0xC0)))) then (begin
counted
end)
else (begin
(U64.plus (counted) (1))
end)))))))

let padded_text (text : Rstr.t) (wanted_width : int) (at_start : bool) : Rstr.t =
begin
let shown_width = (width (text)) in
(if (U64.is_gte (shown_width) (wanted_width)) then (begin
text
end)
else ((if at_start then (begin
(Rstr.concat ((Rstr.repeat (" ") (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 680) *)
(U64.minus (wanted_width) (shown_width))))) (text))
end)
else (begin
(Rstr.concat (text) ((Rstr.repeat (" ") (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 682) *)
(U64.minus (wanted_width) (shown_width))))))
end))))
end

(* port-suspect 4 long-function: 57 lines (Roc line 615) *)
let grouped_columns (pieces : Rstr.t Rlist.t) (data_lengths : int Rlist.t) (items : Heap.value Rlist.t) (columns : int) (has_more : bool) : Rstr.t Rlist.t =
begin
let output_length = (Rlist.len (data_lengths)) in
let max_line_lengths = (Rlist.empty) in
let column = (0) in
let rec loop_1 column max_line_lengths =
(if (U64.is_lt (column) (columns)) then (begin
let longest = (0) in
let j = (column) in
let rec loop_2 j longest =
(if (U64.is_lt (j) (output_length)) then (begin
let longest = (U64.max (longest) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 625) *)
(match (Rlist.get (data_lengths) (j)) with Ok value -> value | Error _ -> (Crash.crash "Inspect.grouped_columns: inside the entries")))) in
let j = (U64.plus (j) (columns)) in
(loop_2 (j) (longest))
end)
else (let max_line_lengths = (Rlist.append (max_line_lengths) ((U64.plus (longest) (2)))) in
let column = ((column) + (1)) in
(loop_1 (column) (max_line_lengths))))
in
loop_2 j longest
end)
else (let numbers_only = (Rlist.all ((Rlist.sublist (items) ~start:(0) ~len:((Rlist.len (pieces))))) ((fun subject ->
(match subject with
| Heap.Number (_) -> (true)
| _ -> (false))))) in
let lines = (Rlist.empty) in
let i = (0) in
let rec loop_3 i lines =
(if (U64.is_lt (i) (output_length)) then (begin
let last = (U64.min ((U64.plus (i) (columns))) (output_length)) in
let line = ("") in
let j = (i) in
let rec loop_4 j line =
(if (U64.is_lt (j) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 644) *)
(U64.minus (last) (1)))) then (begin
let cell = ((
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 645) *)
(match (Rlist.get (pieces) (j)) with Ok value -> value | Error _ -> (Crash.crash "Inspect.grouped_columns: inside the entries"))) ^ ", ") in
let pad = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 646) *)
(match (Rlist.get (max_line_lengths) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 646) *)
(U64.minus (j) (i)))) with Ok value -> value | Error _ -> (Crash.crash "Inspect.grouped_columns: a column the line has")) in
let line = (Rstr.concat (line) ((padded_text (cell) (pad) (numbers_only)))) in
let j = (U64.plus (j) (1)) in
(loop_4 (j) (line))
end)
else (let final = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 650) *)
(match (Rlist.get (pieces) (j)) with Ok value -> value | Error _ -> (Crash.crash "Inspect.grouped_columns: inside the entries")) in
let line = (if numbers_only then (begin
(Rstr.concat (line) ((padded_text (final) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 656) *)
(U64.minus (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 656) *)
(match (Rlist.get (max_line_lengths) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 656) *)
(U64.minus (j) (i)))) with Ok value -> value | Error _ -> (Crash.crash "Inspect.grouped_columns: a column the line has"))) (2))) (true))))
end)
else (begin
(Rstr.concat (line) (final))
end)) in
let lines = (Rlist.append (lines) (line)) in
let i = (U64.plus (i) (columns)) in
(loop_3 (i) (lines))))
in
loop_4 j line
end)
else ((if has_more then (begin
(Rlist.append (lines) (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 667) *)
(match (Rlist.last (pieces)) with Ok value -> value | Error _ -> (Crash.crash "Inspect.grouped_columns: the more-items entry is last"))))
end)
else (begin
lines
end))))
in
loop_3 i lines))
in
loop_1 column max_line_lengths
end

let js_round (x : float) : int =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 612) *)
(match (F64.floor_to_u64_try ((F64.plus (x) (0.5)))) with Ok value -> value | Error _ -> 0)

let group_array_elements (context : context) (pieces : Rstr.t Rlist.t) (items : Heap.value Rlist.t) : Rstr.t Rlist.t =
begin
let has_more = (U64.is_gt ((Rlist.len (items))) (100)) in
let output_length = (if has_more then (begin

(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 583) *)
(U64.minus ((Rlist.len (pieces))) (1))
end)
else (begin
(Rlist.len (pieces))
end)) in
let data_lengths = (Rlist.map ((Rlist.sublist (pieces) ~start:(0) ~len:(output_length))) (width)) in
let total_length = (Rlist.fold (data_lengths) (0) ((fun total length ->
(U64.plus ((U64.plus (total) (length))) (2))))) in
let max_length = (Rlist.fold (data_lengths) (0) ((fun most length ->
(U64.max (most) (length))))) in
let actual_max = (U64.plus (max_length) (2)) in
(if (((U64.is_lt ((U64.plus ((U64.times (actual_max) (3))) ((context).indent))) (break_length))) && ((((F64.is_gt ((let evaluated_1 = (U64.to_f64 (total_length)) in
let evaluated_2 = (U64.to_f64 (actual_max)) in
(F64.div_by (evaluated_1) (evaluated_2)))) (5.0))) || ((U64.is_lte (max_length) (6)))))) then (begin
let average_bias = (F64.sqrt ((let evaluated_1 = (U64.to_f64 (actual_max)) in
let evaluated_2 = (let evaluated_1 = (U64.to_f64 (total_length)) in
let evaluated_2 = (U64.to_f64 ((Rlist.len (pieces)))) in
(F64.div_by (evaluated_1) (evaluated_2))) in
(F64.minus (evaluated_1) (evaluated_2))))) in
let biased_max = (F64.max ((F64.minus ((F64.minus ((U64.to_f64 (actual_max))) (3.0))) (average_bias))) (1.0)) in
let by_area = (js_round ((F64.div_by ((F64.sqrt ((let evaluated_1 = (F64.times (2.5) (biased_max)) in
let evaluated_2 = (U64.to_f64 (output_length)) in
(F64.times (evaluated_1) (evaluated_2)))))) (biased_max)))) in
let by_width = (U64.div_trunc_by (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 595) *)
(U64.minus (break_length) ((context).indent))) (actual_max)) in
let columns = (Rlist.fold ((Rlist.of_list [ by_area; by_width; 12; 15 ])) (15) ((fun least candidate ->
(U64.min (least) (candidate))))) in
(if (U64.is_lte (columns) (1)) then (begin
pieces
end)
else (begin
(grouped_columns (pieces) (data_lengths) (items) (columns) (has_more))
end))
end)
else (begin
pieces
end))
end

let is_below_break_length (pieces : Rstr.t Rlist.t) (start : int) : bool =
begin
let total = ref ((U64.plus ((Rlist.len (pieces))) (start))) in
(if (U64.is_gt ((U64.plus (!total) ((Rlist.len (pieces))))) (break_length)) then (begin
false
end)
else (let fits = ref (true) in
Rlist.iter (pieces) (fun o ->
begin
total := (U64.plus (!total) ((width (o))));
(if (U64.is_gt (!total) (break_length)) then (begin
fits := false;
()
end))
end);
!fits))
end

let reduce_to_single_string (context : context) (formatted_entries : entries) (recurse : int) : Rstr.t =
begin
let entries = (Rlist.len ((formatted_entries).pieces)) in
let pieces = (match (formatted_entries).kind with
| Array_kind (items) when (U64.is_gt (entries) (6)) -> ((group_array_elements (context) ((formatted_entries).pieces) (items)))
| _ -> ((formatted_entries).pieces)) in
let joined = (Rstr.join_with (pieces) (", ")) in
let start = (U64.plus ((U64.plus ((U64.plus ((Rlist.len (pieces))) ((context).indent))) ((Rstr.count_utf8_bytes ((formatted_entries).open_))))) (10)) in
let fits = (((U64.is_lt (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 552) *)
(U64.minus ((context : context).depth_now) (recurse))) (3))) && ((((U64.is_eq (entries) ((Rlist.len (pieces))))) && ((((is_below_break_length (pieces) (start))) && ((not ((Rstr.contains (joined) ("\n")))))))))) in
(if fits then (begin
(((formatted_entries).open_) ^ " " ^ (joined) ^ " " ^ ((formatted_entries).close))
end)
else (begin
let indentation = ("\n" ^ ((Rstr.repeat (" ") ((context).indent)))) in
(((formatted_entries).open_) ^ (indentation) ^ "  " ^ ((Rstr.join_with (pieces) (("," ^ (indentation) ^ "  ")))) ^ (indentation) ^ ((formatted_entries).close))
end))
end

let hex_escape (byte : int) : int Rlist.t =
begin
let digits = (Rstr.to_utf8 ("0123456789ABCDEF")) in
(let evaluated_3 = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 506) *)
(match (Rlist.get (digits) ((U8.to_u64 ((U8.div_trunc_by (byte) (16)))))) with Ok value -> value | Error _ -> (Crash.crash "Inspect.hex_escape: a digit below 16")) in
let evaluated_4 = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 507) *)
(match (Rlist.get (digits) ((U8.to_u64 ((U8.rem_by (byte) (16)))))) with Ok value -> value | Error _ -> (Crash.crash "Inspect.hex_escape: a digit below 16")) in
(Rlist.of_list [ 92 (* '\\' *); 120 (* 'x' *); evaluated_3; evaluated_4 ]))
end

(* port-suspect 4 long-function: 44 lines (Roc line 455) *)
let escaped_text (text : Rstr.t) : Rstr.t =
begin
let quote = (if (not ((Rstr.contains (text) ("'")))) then (begin
39 (* '\'' *)
end)
else ((if (not ((Rstr.contains (text) ("\"")))) then (begin
34 (* '"' *)
end)
else ((if (((not ((Rstr.contains (text) ("`"))))) && ((not ((Rstr.contains (text) ("${")))))) then (begin
96 (* '`' *)
end)
else (begin
39 (* '\'' *)
end)))))) in
let bytes = (Rstr.to_utf8 (text)) in
let out = ref ((Rlist.of_list [ quote ])) in
let i = ref (0) in
while (U64.is_lt (!i) ((Rlist.len (bytes)))) do
begin
let byte = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 469) *)
(match (Rlist.get (bytes) (!i)) with Ok value -> value | Error _ -> (Crash.crash "Inspect.escaped_text: inside the text")) in
let next = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 470) *)
(match (Rlist.get (bytes) ((U64.plus (!i) (1)))) with Ok value -> value | Error _ -> 0) in
(if (((U8.is_eq (byte) (0xC2))) && ((((U8.is_gte (next) (0x80))) && ((U8.is_lte (next) (0x9F)))))) then (begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 472) *)
(Rlist.concat (!out) ((hex_escape (next))));
i := (U64.plus (!i) (2));
()
end)
else (begin
out := (if (((U8.is_eq (byte) (quote))) && ((U8.is_eq (byte) (39 (* '\'' *))))) then (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 476) *)
(Rlist.concat (!out) ((Rlist.of_list [ 92 (* '\\' *); 39 (* '\'' *) ])))
end)
else ((if (U8.is_eq (byte) (92 (* '\\' *))) then (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 478) *)
(Rlist.concat (!out) ((Rlist.of_list [ 92 (* '\\' *); 92 (* '\\' *) ])))
end)
else ((if (U8.is_eq (byte) (8)) then (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 480) *)
(Rlist.concat (!out) ((Rlist.of_list [ 92 (* '\\' *); 98 (* 'b' *) ])))
end)
else ((if (U8.is_eq (byte) (9 (* '\t' *))) then (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 482) *)
(Rlist.concat (!out) ((Rlist.of_list [ 92 (* '\\' *); 116 (* 't' *) ])))
end)
else ((if (U8.is_eq (byte) (10 (* '\n' *))) then (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 484) *)
(Rlist.concat (!out) ((Rlist.of_list [ 92 (* '\\' *); 110 (* 'n' *) ])))
end)
else ((if (U8.is_eq (byte) (12)) then (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 486) *)
(Rlist.concat (!out) ((Rlist.of_list [ 92 (* '\\' *); 102 (* 'f' *) ])))
end)
else ((if (U8.is_eq (byte) (13 (* '\r' *))) then (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 488) *)
(Rlist.concat (!out) ((Rlist.of_list [ 92 (* '\\' *); 114 (* 'r' *) ])))
end)
else ((if (((U8.is_lt (byte) (32))) || ((U8.is_eq (byte) (127)))) then (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 490) *)
(Rlist.concat (!out) ((hex_escape (byte))))
end)
else (begin

(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 492) *)
(Rlist.append (!out) (byte))
end))))))))))))))));
i := (U64.plus (!i) (1));
()
end))
end
done;

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 497) *)
(match (Rstr.from_utf8 ((Rlist.append (!out) (quote)))) with Ok value -> value | Error _ -> (Crash.crash "Inspect.escaped_text: whole characters are copied"))
end

let is_key_start (byte : int) : bool =
(((((U8.is_gte (byte) (97 (* 'a' *)))) && ((U8.is_lte (byte) (122 (* 'z' *)))))) || ((((((U8.is_gte (byte) (65 (* 'A' *)))) && ((U8.is_lte (byte) (90 (* 'Z' *)))))) || ((U8.is_eq (byte) (95 (* '_' *)))))))

let key_text (key : Rstr.t) : Rstr.t =
begin
let bytes = (Rstr.to_utf8 (key)) in
let starts_well = (match (Rlist.first (bytes)) with
| Ok (byte) -> ((is_key_start (byte)))
| Error (List_was_empty) -> (false)) in
let is_bare = ((starts_well) && ((Rlist.all (bytes) ((fun byte ->
(((is_key_start (byte))) || ((((U8.is_gte (byte) (48 (* '0' *)))) && ((U8.is_lte (byte) (57 (* '9' *)))))))))))) in
(if is_bare then (begin
key
end)
else (begin
(escaped_text (key))
end))
end

(* An array index's position in a list: the index itself while the
   target's int holds it (Int_bound). Past that, only in the browser (2^30
   under wasm_of_ocaml, 2^31 under js_of_ocaml, where JavaScript's indices
   go to 2^32 - 2), no list is as long, so max_int stands for it: every
   length compares with it as with the index itself, and a read, a write or
   `in` gives native's answer. A caller that needs the index's value reads
   the float (index_number_of_key). *)
let position_of_index (index : float) : int = if Int_bound.holds index then int_of_float index else max_int

(* The array index a key spells, exactly, as a float: canonical decimal
   digits below 2^32 - 1. *)
let index_number_of_key (key : Rstr.t) : (float, index_of_key_error) result =
begin
let bytes = (Rstr.to_utf8 (key)) in
(if (((Rlist.is_empty (bytes))) || ((((U64.is_gt ((Rlist.len (bytes))) (10))) || ((((U64.is_gt ((Rlist.len (bytes))) (1))) && ((U8.is_eq (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 388) *)
(match (Rlist.get (bytes) (0)) with Ok value -> value | Error _ -> (Crash.crash "Inspect.index_of_key: a key of two bytes or more"))) (48 (* '0' *))))))))) then (begin
Error (Not_index)
end)
else ((if (Rlist.all (bytes) ((fun byte ->
(((U8.is_gte (byte) (48 (* '0' *)))) && ((U8.is_lte (byte) (57 (* '9' *)))))))) then (begin
(* Read as a float, exact to ten digits: 2^32 - 1 passes a 31- or 32-bit
   int (wasm_of_ocaml, js_of_ocaml). *)
let parsed = (Rlist.fold (bytes) (0.0) ((fun accumulated byte ->
(let evaluated_1 = (F64.times (accumulated) (10.0)) in
let evaluated_2 = (U8.to_f64 ((U8.minus (byte) (48 (* '0' *))))) in
(F64.plus (evaluated_1) (evaluated_2)))))) in
(if (F64.is_lt (parsed) (4294967295.0)) then (begin
Ok (parsed)
end)
else (begin
Error (Not_index)
end))
end)
else (begin
Error (Not_index)
end))))
end

(* The position in a list of the index a key spells (position_of_index). *)
let index_of_key (key : Rstr.t) : (int, index_of_key_error) result = Result.map position_of_index (index_number_of_key key)

let properties_in_key_order (properties : Heap.Properties.t) : Heap.property Rlist.t =
begin
let indexed = ref (Rlist.empty) in
let named = ref (Rlist.empty) in
Rlist.iter (Heap.Properties.listed properties) (fun p ->
begin
(match (index_number_of_key ((p : Heap.property).key)) with
| Ok (index) -> (begin
indexed := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 364) *)
(Rlist.append (!indexed) (({ index = index; prop = p } : properties_in_key_order_index_prop)));
()
end)
| Error (Not_index) -> (begin
named := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 367) *)
(Rlist.append (!named) (p));
()
end))
end);
let sorted = (Rlist.sort_with ~before:Before ~same:Same (!indexed) ((fun left right ->
(if (F64.is_lt ((left).index) ((right).index)) then (begin
Before
end)
else ((if (F64.is_gt ((left).index) ((right).index)) then (begin
After
end)
else (begin
Same
end))))))) in
(Rlist.concat ((Rlist.map (sorted) ((fun x ->
(x).prop)))) (!named))
end

let plain (context : context) (text : Rstr.t) : formatted =
({ text = text; depth_now = (context : context).depth_now } : formatted)

let instance_listed : Rstr.t = "unsupported: printing or listing a class instance"

let number_text (number : float) : Rstr.t =
(if (((F64.is_eq (number) (0.0))) && ((F64.is_lt ((F64.div_by (1.0) (number))) (0.0)))) then (begin
"-0"
end)
else (begin
(Number_text.number_text (number))
end))

let pieces_after_newlines (text : Rstr.t) : Rstr.t Rlist.t =
begin
let parts = (Rstr.split_on (text) ("\n")) in
let last = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 437) *)
(U64.minus ((Rlist.len (parts))) (1)) in
let out = ref (Rlist.empty) in
let i = ref (0) in
Rlist.iter (parts) (fun part ->
begin
(if (U64.is_lt (!i) (last)) then (begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 442) *)
(Rlist.append (!out) (((part) ^ "\n")));
()
end)
else ((if (not ((Rstr.is_empty (part)))) then (begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 444) *)
(Rlist.append (!out) (part));
()
end))));
i := ((!i) + (1));
()
end);
!out
end

let string_literal (text : Rstr.t) (indent : int) : Rstr.t =
begin
let length = (width (text)) in
(if (((U64.is_gt (length) (16))) && ((U64.is_gt ((U64.plus ((U64.plus (length) (indent))) (4))) (break_length)))) then (begin
let pieces = (pieces_after_newlines (text)) in
(let evaluated_1 = (Rlist.map (pieces) (escaped_text)) in
let evaluated_2 = (" +\n" ^ ((Rstr.repeat (" ") ((U64.plus (indent) (2)))))) in
(Rstr.join_with (evaluated_1) (evaluated_2)))
end)
else (begin
(escaped_text (text))
end))
end

let rec format_value (context : context) (subject : Heap.value) (recurse : int) : formatted =
(match subject with
| Heap.Number (number) -> ((plain (context) ((number_text (number)))))
| Heap.Text (text) -> ((plain (context) ((string_literal ((Text_value.to_string (text))) ((context).indent)))))
| Heap.Boolean (truth) -> ((plain (context) ((if truth then (begin
"true"
end)
else (begin
"false"
end)))))
| Heap.Null -> ((plain (context) ("null")))
| Heap.Undefined -> ((plain (context) ("undefined")))
| Heap.Reference (id) -> ((format_cell (context) (id) (recurse))))

(* port-suspect 4 long-function: 73 lines (Roc line 132) *)
and format_cell (context : context) (id : int) (recurse : int) : formatted =
(match (Heap_store.cell ((context).store) (id)) with
| Heap.Fun (closure) -> (begin
let ({ name; form; _ } : Ast.function_definition) = (closure : Heap.closure).fun_ in
(if ((form) = (Ast.Makes_instances)) then (begin
(raise (Run_status.Refused (Run_status.Unsupported ("unsupported: printing a class"))))
end)
else ((match name with
(* An empty name is anonymous, as node prints it: a `"": function () {}`
   key or a `""() {}` method names its function "". *)
| None | Some "" -> (plain (context) ("[Function (anonymous)]"))
| Some (name) -> (plain (context) (("[Function: " ^ (name) ^ "]"))))))
end)
| Heap.Builtin (native, _) -> ((plain (context) (("[Function: " ^ ((Heap.native_name (native))) ^ "]"))))
| Heap.Namespace (name, _) -> ((raise (Run_status.Refused (Run_status.Unsupported (("unsupported: printing the builtin object " ^ (name)))))))
| Heap.Timer_handle (_) -> ((raise (Run_status.Refused (Run_status.Unsupported ("unsupported: printing a timer, what setTimeout and setInterval answer")))))
| Heap.Failure (_, _) -> ((raise (Run_status.Refused (Run_status.Unsupported ("unsupported: printing an error (node prints its stack)")))))
| Heap.Iteration (_) -> ((raise (Run_status.Refused (Run_status.Unsupported ("unsupported: printing an iterator")))))
| Heap.Instance (_, _) -> ((raise (Run_status.Refused (Run_status.Unsupported (instance_listed)))))
| (Heap.Unready_variable | Heap.Variable (_) | Heap.Environment (_)) -> ((Crash.crash "Inspect.format_cell: no JavaScript value refers to a VM box or an environment"))
| Heap.Map_of (table) -> ((format_table (context) ~id:(id) ~name:("Map") ~table:(table) ~pairs:(true) (recurse)))
| Heap.Set_of (table) -> ((format_table (context) ~id:(id) ~name:("Set") ~table:(table) ~pairs:(false) (recurse)))
| Heap.Array (items) -> (begin
(if (Rlist.contains ~eq:U64.is_eq ((context).seen) (id)) then (begin
(raise (Run_status.Refused (Run_status.Unsupported ("unsupported: printing a circular structure"))))
end)
else ((if (U64.is_eq (Heap.Items.count items) (0)) then (begin
(plain (context) ("[]"))
end)
else ((if (U64.is_gt (recurse) (2)) then (begin
(plain (context) ("[Array]"))
end)
else (begin
(let evaluated_1 = ({ (context) with depth_now = (U64.plus (recurse) (1)); seen = (Rlist.append ((context).seen) (id)) } : context) in
let evaluated_3 = (U64.plus (recurse) (1)) in
(format_array (evaluated_1) (items) (evaluated_3)))
end))))))
end)
| Heap.Object (properties) -> (begin
(if (Rlist.contains ~eq:U64.is_eq ((context).seen) (id)) then (begin
(raise (Run_status.Refused (Run_status.Unsupported ("unsupported: printing a circular structure"))))
end)
else ((if (Heap.Properties.is_empty (properties)) then (begin
(plain (context) ("{}"))
end)
else ((if (U64.is_gt (recurse) (2)) then (begin
(plain (context) ("[Object]"))
end)
else (begin
(let evaluated_1 = ({ (context) with depth_now = (U64.plus (recurse) (1)); seen = (Rlist.append ((context).seen) (id)) } : context) in
let evaluated_3 = (U64.plus (recurse) (1)) in
(format_object (evaluated_1) (properties) (evaluated_3)))
end))))))
end))

(* port-suspect 4 long-function: 42 lines (Roc line 207) *)
and format_array (context : context) (items : Heap.Items.t) (recurse : int) : formatted =
begin
let shown = (Heap.Items.listed_range items ~start:(0) ~len:(100)) in
let depth_now = ref ((context : context).depth_now) in
let out = ref (Rlist.empty) in
Rlist.iter (shown) (fun item ->
begin
let formatted = (format_value (({ (context) with indent = (U64.plus ((context).indent) (2)); depth_now = !depth_now } : context)) (item) (recurse)) in
depth_now := (formatted : formatted).depth_now;
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 222) *)
(Rlist.append (!out) ((formatted).text));
()
end);
let more = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 224) *)
(U64.minus ((Heap.Items.count items)) ((Rlist.len (shown)))) in
let pieces = (if (U64.is_gt (more) (0)) then (begin
let plural = (if (U64.is_gt (more) (1)) then (begin
"s"
end)
else (begin
""
end)) in
(Rlist.append (!out) (("... " ^ ((U64.to_str (more))) ^ " more item" ^ (plural))))
end)
else (begin
!out
end)) in
({ text = (reduce_to_single_string (({ (context) with depth_now = !depth_now } : context)) (({ pieces = pieces; open_ = "["; close = "]"; kind = Array_kind (Heap.Items.listed_range items ~start:0 ~len:101) } : entries)) (recurse)); depth_now = !depth_now } : formatted)
end

and format_object (context : context) (properties : Heap.Properties.t) (recurse : int) : formatted =
begin
let depth_now = ref ((context : context).depth_now) in
let out = ref (Rlist.empty) in
Rlist.iter ((properties_in_key_order (properties))) (fun p ->
begin
let formatted = (format_value (({ (context) with indent = (U64.plus ((context).indent) (2)); depth_now = !depth_now } : context)) ((p : Heap.property).value) (recurse)) in
depth_now := (formatted : formatted).depth_now;
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 265) *)
(Rlist.append (!out) ((((key_text ((p : Heap.property).key))) ^ ": " ^ ((formatted).text))));
()
end);
({ text = (reduce_to_single_string (({ (context) with depth_now = !depth_now } : context)) (({ pieces = !out; open_ = "{"; close = "}"; kind = Object_kind } : entries)) (recurse)); depth_now = !depth_now } : formatted)
end

(* port-suspect 4 long-function: 57 lines (Roc line 297) *)
and format_table (context : context) ~id:(id) ~name:(name) ~table:(table) ~pairs:(pairs) (recurse : int) : formatted =
(if (Rlist.contains ~eq:U64.is_eq ((context).seen) (id)) then (begin
(raise (Run_status.Refused (Run_status.Unsupported ("unsupported: printing a circular structure"))))
end)
else ((if (U64.is_eq ((table : Heap.table).size) (0)) then (begin
(plain (context) (((name) ^ "(0) {}")))
end)
else ((if (U64.is_gt (recurse) (2)) then (begin
(plain (context) (("[" ^ (name) ^ "]")))
end)
else (begin
let inner = (let evaluated_2 = (U64.plus (recurse) (1)) in
let evaluated_4 = (U64.plus ((context).indent) (2)) in
({ (context) with depth_now = evaluated_2; seen = (Rlist.append ((context).seen) (id)); indent = evaluated_4 } : context)) in
let depth_now = ref ((inner : context).depth_now) in
let out = ref (Rlist.empty) in
Rlist.iter ((table : Heap.table).entries) (fun entry ->
begin
(match (entry : Heap.entry).held with
| Heap.Standing { key = key; value = value; _ } when (U64.is_lt ((Rlist.len (!out))) (100)) -> (begin
let shown_key = (format_value (({ (inner) with depth_now = !depth_now } : context)) (key) ((U64.plus (recurse) (1)))) in
depth_now := (shown_key : formatted).depth_now;
(if pairs then (begin
let shown_value = (format_value (({ (inner) with depth_now = !depth_now } : context)) (value) ((U64.plus (recurse) (1)))) in
depth_now := (shown_value : formatted).depth_now;
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 321) *)
(Rlist.append (!out) ((((shown_key).text) ^ " => " ^ ((shown_value).text))));
()
end)
else (begin
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 323) *)
(Rlist.append (!out) ((shown_key).text));
()
end))
end)
| _ -> (()))
end);
let more = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 329) *)
(U64.minus ((table : Heap.table).size) ((Rlist.len (!out)))) in
let pieces = (if (U64.is_gt (more) (0)) then (begin
let plural = (if (U64.is_gt (more) (1)) then (begin
"s"
end)
else (begin
""
end)) in
(Rlist.append (!out) (("... " ^ ((U64.to_str (more))) ^ " more item" ^ (plural))))
end)
else (begin
!out
end)) in
({ text = (let evaluated_2 = ({ pieces = pieces; open_ = ((name) ^ "(" ^ ((U64.to_str ((table : Heap.table).size))) ^ ") {"); close = "}"; kind = Object_kind } : entries) in
let evaluated_3 = (U64.plus (recurse) (1)) in
(reduce_to_single_string (({ (context) with depth_now = !depth_now } : context)) (evaluated_2) (evaluated_3))); depth_now = !depth_now } : formatted)
end))))))

let inspect (store : Heap_store.t) (subject : Heap.value) : (Rstr.t, Run_status.refusal) result =
(match (begin
let formatted = (format_value (({ store = store; indent = 0; depth_now = 0; seen = Rlist.empty } : context)) (subject) (0)) in
(formatted).text
end) with value -> Ok value | exception Run_status.Refused error -> Error error)

let line_of (store : Heap_store.t) (values : Heap.value Rlist.t) : (Rstr.t, Run_status.refusal) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 36) *)
let exception Early_return of (Rstr.t, Run_status.refusal) result in
try
begin
(match (Rlist.first (values)) with
| Ok (Heap.Text (text)) when (((U64.is_gt ((Rlist.len (values))) (1))) && ((has_format_directive ((Text_value.to_string (text)))))) -> (begin
raise (Early_return (Error (Run_status.Unsupported ("unsupported: console.log format directives (`%`)"))))
end)
| _ -> (()));
let parts = ref (Rlist.empty) in
Rlist.iter (values) (fun subject ->
begin
let shown = (match subject with
| Heap.Text (text) -> ((Text_value.to_string (text)))
| _ -> ((match (inspect (store) (subject)) with Ok value -> value | Error error -> raise (Early_return (Error error))))) in
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 49) *)
(Rlist.append (!parts) (shown));
()
end);
Ok ((Rstr.join_with (!parts) (" ")))
end
with Early_return value -> value
