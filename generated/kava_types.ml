(* Generated from kava/roc/KavaTypes.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type shape = Number | Whole32 | Whole64 | Text | Boolean | Big | Items of shape | Record of (Rstr.t * shape) Rlist.t | Instance of Rstr.t | Keyed of shape * shape | Members of shape

type alias = { name : Rstr.t; shape : shape }

type reading = { shape : shape; next : int }

type byte_order_result = 
(* port-suspect 2 anonymous-union-type: named for the union byte_order takes as result (Roc line 76) *)
Before | Same | After

type fault_at_argument = 
(* port-suspect 2 anonymous-record-type: named for the record fault_at takes as argument (Roc line 116) *)
{ index : int; 
(* port-suspect 3 string-builder-declined: its field name is shared with Lexer.Fault; KavaOwnership.tree_of prepends to it (Roc line 116) *)
why : Rstr.t }

type check_at_depth_argument = 
(* port-suspect 2 anonymous-record-type: named for the record check_at_depth takes as argument (Roc line 323) *)
{ subject : Rstr.t; depth : int }

exception Fault of Lexer.fault

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let byte_order (one : Rstr.t) (other : Rstr.t) : byte_order_result =
begin
let left = (Rstr.to_utf8 (one)) in
let right = (Rstr.to_utf8 (other)) in
let at = (0) in
let order = (Same) in
let rec loop_1 at order =
(if ((((order) = (Same))) && ((((U64.is_lt (at) ((Rlist.len (left))))) || ((U64.is_lt (at) ((Rlist.len (right)))))))) then (begin
let order = (match (let evaluated_1 = (Rlist.get (left) (at)) in
let evaluated_2 = (Rlist.get (right) (at)) in
(evaluated_1, evaluated_2)) with
| (Ok (left_byte), Ok (right_byte)) -> ((if (U8.is_lt (left_byte) (right_byte)) then (begin
Before
end)
else ((if (U8.is_gt (left_byte) (right_byte)) then (begin
After
end)
else (begin
Same
end)))))
| (Error (_), Ok (_)) -> (Before)
| (Ok (_), Error (_)) -> (After)
| _ -> (Same)) in
let at = ((at) + (1)) in
(loop_1 (at) (order))
end)
else (order))
in
loop_1 at order
end

let sorted_texts (texts : Rstr.t Rlist.t) : Rstr.t Rlist.t =
(Rlist.sort_with ~before:Before ~same:Same (texts) (byte_order))

let rec spelling (shape : shape) : Rstr.t =
(match shape with
| Number -> ("number")
| Whole32 -> ("i32")
| Whole64 -> ("i64")
| Text -> ("string")
| Boolean -> ("boolean")
| Big -> ("bigint")
| Items (inner) -> ((((spelling (inner))) ^ "[]"))
| Record (fields) -> (begin
let spelled = (Rlist.map (fields) ((fun (field_name, field) ->
((field_name) ^ ": " ^ ((spelling (field))))))) in
("{ " ^ ((Rstr.join_with ((sorted_texts (spelled))) (", "))) ^ " }")
end)
| Instance (class_name) -> (class_name)
| Keyed (key, value) -> ((let evaluated_1 = ((spelling (key))) in
let evaluated_2 = ((spelling (value))) in
("Map<" ^ evaluated_1 ^ ", " ^ evaluated_2 ^ ">")))
| Members (item) -> (("Set<" ^ ((spelling (item))) ^ ">")))

let kind_at (tokens : Kava_tokens.spanned Rlist.t) (index : int) : Lexer.token_kind =
(match (Rlist.get (tokens) (index)) with
| Ok (found) -> ((found : Kava_tokens.spanned).kind)
| Error (Out_of_bounds) -> (Lexer.End))

let fault_at (tokens : Kava_tokens.spanned Rlist.t) (place : fault_at_argument) : Lexer.fault =
begin
let why = (place).why in
let no_end = "KavaTypes.fault_at: every token list ends with its `End`" in
let found = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 120) *)
(match (Rlist.get (tokens) ((place).index)) with Ok value -> value | Error _ -> 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 120) *)
(match (Rlist.last (tokens)) with Ok value -> value | Error _ -> (Crash.crash no_end))) in
({ why = why; position = ({ line = (found : Kava_tokens.spanned).line; column = (found : Kava_tokens.spanned).column } : Lexer.source_position) } : Lexer.fault)
end

let closed_at (tokens : Kava_tokens.spanned Rlist.t) (index : int) : int =
(match (kind_at (tokens) (index)) with
| Lexer.Punct (">") -> ((U64.plus (index) (1)))
| Lexer.Punct (">>") -> (begin
let nested = "a `>>` closes two types at once: write `> >`" in
(raise (Fault ((fault_at (tokens) (({ index = index; why = nested } : fault_at_argument))))))
end)
| _ -> ((raise (Fault ((fault_at (tokens) (({ index = index; why = "expected `>` to close a Map's or a Set's type" } : fault_at_argument))))))))

let named_shape (word : Rstr.t) : shape =
(match word with
| "number" -> (Number)
| "i32" -> (Whole32)
| "i64" -> (Whole64)
| "string" -> (Text)
| "boolean" -> (Boolean)
| "bigint" -> (Big)
| _ -> (Instance (word)))

let rec shape_at (tokens : Kava_tokens.spanned Rlist.t) (index : int) : (reading, Lexer.fault) result =
(match (begin
let after_word = (match (kind_at (tokens) (index)) with
| Lexer.Name ("own") -> ((U64.plus (index) (1)))
| Lexer.Name ("lent") -> ((U64.plus (index) (1)))
| _ -> (index)) in
let primary = (primary_at (tokens) (after_word)) in
let shape = ((primary : reading).shape) in
let next = ((primary).next) in
let rec loop_1 next shape =
(if (((Lexer.token_kind_is_eq ((kind_at (tokens) (next))) (Lexer.Punct ("[")))) && ((Lexer.token_kind_is_eq ((kind_at (tokens) ((U64.plus (next) (1))))) (Lexer.Punct ("]"))))) then (begin
let shape = Items (shape) in
let next = (U64.plus (next) (2)) in
(loop_1 (next) (shape))
end)
else (({ shape = shape; next = next } : reading)))
in
loop_1 next shape
end) with value -> Ok value | exception Fault error -> Error error)

and primary_at (tokens : Kava_tokens.spanned Rlist.t) (index : int) : reading =
(match (kind_at (tokens) (index)) with
| Lexer.Name ("Map") when (Lexer.token_kind_is_eq ((kind_at (tokens) ((U64.plus (index) (1))))) (Lexer.Punct ("<"))) -> (begin
let key = (key_at (tokens) ((U64.plus (index) (2)))) in
(if not (Lexer.token_kind_is_eq ((kind_at (tokens) ((key).next))) (Lexer.Punct (","))) then (begin
(raise (Fault ((fault_at (tokens) (({ index = (key).next; why = "expected `,` after a Map's key type: `Map<string, i64>`" } : fault_at_argument))))))
end)
else (let value = (or_fault ((shape_at (tokens) ((U64.plus ((key).next) (1)))))) in
let next = (closed_at (tokens) ((value).next)) in
({ shape = Keyed ((key : reading).shape, (value : reading).shape); next = next } : reading)))
end)
| Lexer.Name ("Set") when (Lexer.token_kind_is_eq ((kind_at (tokens) ((U64.plus (index) (1))))) (Lexer.Punct ("<"))) -> (begin
let item = (key_at (tokens) ((U64.plus (index) (2)))) in
let next = (closed_at (tokens) ((item).next)) in
({ shape = Members ((item : reading).shape); next = next } : reading)
end)
| Lexer.Name (word) -> (({ shape = (named_shape (word)); next = (U64.plus (index) (1)) } : reading))
| Lexer.Punct ("(") -> (begin
let inner = (or_fault ((shape_at (tokens) ((U64.plus (index) (1)))))) in
(if (Lexer.token_kind_is_eq ((kind_at (tokens) ((inner).next))) (Lexer.Punct (")"))) then (begin
({ shape = (inner : reading).shape; next = (U64.plus ((inner).next) (1)) } : reading)
end)
else (begin
(raise (Fault ((fault_at (tokens) (({ index = (inner).next; why = "expected `)` to close a type" } : fault_at_argument))))))
end))
end)
| Lexer.Punct ("{") -> ((record_at (tokens) ((U64.plus (index) (1)))))
| _ -> ((raise (Fault ((fault_at (tokens) (({ index = index; why = "expected a type" } : fault_at_argument))))))))

and key_at (tokens : Kava_tokens.spanned Rlist.t) (index : int) : reading =
begin
let read = (or_fault ((shape_at (tokens) (index)))) in
(match (read : reading).shape with
| (Text | Whole32 | Whole64) -> (read)
| other -> (begin
let spelled = (spelling (other)) in
let why = (Rstr.join_with ((Rlist.of_list [ "a Map's key or a Set's item is a string, an i32 or an i64,"; ("not " ^ (spelled) ^ ":"); "a number may be NaN or -0, and an object is keyed by its identity:"; "key by a string or an integer id" ])) (" ")) in
(raise (Fault ((fault_at (tokens) (({ index = index; why = why } : fault_at_argument))))))
end))
end

(* port-suspect 4 long-function: 41 lines (Roc line 272) *)
and record_at (tokens : Kava_tokens.spanned Rlist.t) (index : int) : reading =
begin
let fields = (Rlist.empty) in
let at = (index) in
let rec loop_1 at fields =
(if not (Lexer.token_kind_is_eq ((kind_at (tokens) (at))) (Lexer.Punct ("}"))) then (begin
let field_name = (or_fault ((match (kind_at (tokens) (at)) with
| Lexer.Name (word) -> (Ok (word))
| _ -> (Error ((fault_at (tokens) (({ index = at; why = "expected a field's name in a record type" } : fault_at_argument)))))))) in
(if not (Lexer.token_kind_is_eq ((kind_at (tokens) ((U64.plus (at) (1))))) (Lexer.Punct (":"))) then (begin
(raise (Fault ((fault_at (tokens) (({ index = (U64.plus (at) (1)); why = "expected `:` after a field's name in a record type" } : fault_at_argument))))))
end)
else (let field = (or_fault ((shape_at (tokens) ((U64.plus (at) (2)))))) in
let fields = (Rlist.append (fields) ((field_name, (field : reading).shape))) in
let at = (if (Lexer.token_kind_is_eq ((kind_at (tokens) ((field).next))) (Lexer.Punct (","))) then (begin
(U64.plus ((field).next) (1))
end)
else ((if (Lexer.token_kind_is_eq ((kind_at (tokens) ((field).next))) (Lexer.Punct ("}"))) then (begin
(field).next
end)
else (begin
(raise (Fault ((fault_at (tokens) (({ index = (field).next; why = "expected `,` or `}` in a record type" } : fault_at_argument))))))
end)))) in
(loop_1 (at) (fields))))
end)
else (({ shape = Record (fields); next = (U64.plus (at) (1)) } : reading)))
in
loop_1 at fields
end

(* port-suspect 4 long-function: 44 lines (Roc line 324) *)
let rec check_at_depth (shape : shape) (place : check_at_depth_argument) : Rstr.t =
begin
let subject = (place).subject in
let depth = (place).depth in
(match shape with
| Number -> (("typeof " ^ (subject) ^ " === \"number\""))
| Whole32 -> (("$kava_is_i32(" ^ (subject) ^ ")"))
| Whole64 -> (("$kava_is_i64(" ^ (subject) ^ ")"))
| Text -> (("typeof " ^ (subject) ^ " === \"string\""))
| Boolean -> (("typeof " ^ (subject) ^ " === \"boolean\""))
| Big -> (("typeof " ^ (subject) ^ " === \"bigint\""))
| Items (inner) -> (begin
let item = ("$kava_item_" ^ ((U64.to_str (depth)))) in
let each = (check_at_depth (inner) (({ subject = item; depth = (U64.plus (depth) (1)) } : check_at_depth_argument))) in
("(Array.isArray(" ^ (subject) ^ ") && " ^ (subject) ^ ".every((" ^ (item) ^ ") => " ^ (each) ^ "))")
end)
| Record (fields) -> (begin
let names = (Rlist.map (fields) ((fun (field_name, _) ->
("\"" ^ (field_name) ^ "\"")))) in
let checks = (Rlist.map (fields) ((fun (field_name, field) ->
(check_at_depth (field) (({ subject = ((subject) ^ "." ^ (field_name)); depth = depth } : check_at_depth_argument)))))) in
let whole = (Rlist.of_list [ ("$kava_is_record(" ^ (subject) ^ ", [" ^ ((Rstr.join_with (names) (", "))) ^ "])") ]) in
("(" ^ ((Rstr.join_with ((Rlist.concat (whole) (checks))) (" && "))) ^ ")")
end)
| Instance (class_name) -> (((subject) ^ " instanceof " ^ (class_name)))
| Keyed (key, value) -> (begin
let named = ("$kava_key_" ^ ((U64.to_str (depth)))) in
let held = ("$kava_value_" ^ ((U64.to_str (depth)))) in
let keys = (check_at_depth (key) (({ subject = named; depth = (U64.plus (depth) (1)) } : check_at_depth_argument))) in
let values = (check_at_depth (value) (({ subject = held; depth = (U64.plus (depth) (1)) } : check_at_depth_argument))) in
let pair = ("[" ^ (named) ^ ", " ^ (held) ^ "]") in
let every = ("Array.from(" ^ (subject) ^ ").every((" ^ (pair) ^ ") => " ^ (keys) ^ " && " ^ (values) ^ ")") in
("(" ^ (subject) ^ " instanceof Map && " ^ (every) ^ ")")
end)
| Members (item) -> (begin
let named = ("$kava_member_" ^ ((U64.to_str (depth)))) in
let each = (check_at_depth (item) (({ subject = named; depth = (U64.plus (depth) (1)) } : check_at_depth_argument))) in
("(" ^ (subject) ^ " instanceof Set && Array.from(" ^ (subject) ^ ").every((" ^ (named) ^ ") => " ^ (each) ^ "))")
end))
end

let check_of (shape : shape) (subject : Rstr.t) : Rstr.t =
(check_at_depth (shape) (({ subject = subject; depth = 1 } : check_at_depth_argument)))
