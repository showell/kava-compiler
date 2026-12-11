(* Generated from kava/roc/KavaTypingAliases.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc
open Try_syntax

type written = { name : Rstr.t; shape : Kava_types.shape; index : int }

type scanned = { aliases : Kava_types.alias Rlist.t; starts : int Rlist.t }

type expanding = { written_aliases : written Rlist.t; classes : Rstr.t Rlist.t; owner : Rstr.t; open_names : Rstr.t Rlist.t }

type alias_name_at_result = 
(* port-suspect 2 anonymous-union-type: named for the union alias_name_at takes as result (Roc line 48) *)
Named of Rstr.t | Unnamed

let builtins : Rstr.t Rlist.t = (Rlist.of_list [ "number"; "i32"; "i64"; "string"; "boolean"; "bigint" ])

let kind_at (tokens : Kava_tokens.spanned Rlist.t) (index : int) : Lexer.token_kind =
(match (Rlist.get (tokens) (index)) with
| Ok (found) -> ((found : Kava_tokens.spanned).kind)
| Error (Out_of_bounds) -> (Lexer.End))

let alias_name_at (tokens : Kava_tokens.spanned Rlist.t) (index : int) : alias_name_at_result =
begin
let on_line = (fun 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 50) *)
at ->
(match (Rlist.get (tokens) (at)) with
| Ok (found) -> ((Equality.break_is_eq ((found : Kava_tokens.spanned).before) (Lexer.Same_line)))
| Error (Out_of_bounds) -> (false))) in
let is_equals = (Lexer.token_kind_is_eq ((kind_at (tokens) ((U64.plus (index) (2))))) (Lexer.Punct ("="))) in
let is_assigned = (((on_line ((U64.plus (index) (2))))) && (is_equals)) in
let is_typed = (Lexer.token_kind_is_eq ((kind_at (tokens) (index))) (Lexer.Name ("type"))) in
(match (kind_at (tokens) ((U64.plus (index) (1)))) with
| Lexer.Name (word) when ((is_typed) && (((is_assigned) && ((on_line ((U64.plus (index) (1)))))))) -> ((if (Kava_reader_syntax.is_infix_word (word)) then (begin
Unnamed
end)
else (begin
Named (word)
end)))
| _ -> (Unnamed))
end

let is_alias_start (tokens : Kava_tokens.spanned Rlist.t) (index : int) : bool =
(((alias_name_at (tokens) (index))) <> (Unnamed))

(* port-suspect 4 long-function: 60 lines (Roc line 181) *)
let rec expansion (shape : Kava_types.shape) (expanding : expanding) : (Kava_types.shape, Rstr.t) result =
(match shape with
| Kava_types.Instance (name) -> (begin
let ({ written_aliases = written_aliases; classes = classes; owner = owner; open_names = open_names; _ } : expanding) = expanding in
(if (Rlist.contains ~eq:Rstr.is_eq (open_names) (name)) then (begin
let through = (Rlist.drop_first (open_names) (1)) in
let how = (if (Rlist.is_empty (through)) then (begin
""
end)
else (begin
let named = (Rlist.map (through) ((fun step ->
("`" ^ (step) ^ "`")))) in
(", through " ^ ((Rstr.join_with (named) (" and "))))
end)) in
Error ((Rstr.join_with ((Rlist.of_list [ ("type: the alias `" ^ (owner) ^ "` names itself" ^ (how) ^ ":"); "an alias is exactly its definition, so it can't hold itself:"; "write the inner type out, or declare a class for it" ])) (" ")))
end)
else (begin
(match (Rlist.find_first (written_aliases) ((fun alias ->
(Rstr.is_eq ((alias).name) (name))))) with
| Ok (alias) -> ((expansion ((alias).shape) (({ (expanding) with open_names = (Rlist.append (open_names) (name)) } : expanding))))
| Error (No_match) -> ((if (Rlist.contains ~eq:Rstr.is_eq (classes) (name)) then (begin
Ok (shape)
end)
else (begin
Error ((Rstr.join_with ((Rlist.of_list [ ("type: the alias `" ^ (owner) ^ "` names `" ^ (name) ^ "`,"); "which is no type of this program:"; ("declare `type " ^ (name) ^ " = <type>;` or `class " ^ (name) ^ "`,"); "or name a type it declares" ])) (" ")))
end))))
end))
end)
| Kava_types.Items (inner) -> (begin
let* tried_1 = (expansion (inner) (expanding)) in
let item = tried_1 in
Ok (Kava_types.Items (item))
end)
| Kava_types.Record (fields) -> (begin
let* tried_2 = (expanded_fields (fields) (expanding)) in
let expanded = tried_2 in
Ok (Kava_types.Record (expanded))
end)
| Kava_types.Keyed (key, value) -> (begin
let* tried_3 = (expansion (value) (expanding)) in
let found = tried_3 in
Ok (Kava_types.Keyed (key, found))
end)
| _ -> (Ok (shape)))

and expanded_fields (fields : (Rstr.t * Kava_types.shape) Rlist.t) (expanding : expanding) : ((Rstr.t * Kava_types.shape) Rlist.t, Rstr.t) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 249) *)
let exception Early_return of ((Rstr.t * Kava_types.shape) Rlist.t, Rstr.t) result in
try
begin
let fields' = ref (Rlist.empty) in
Rlist.iter (fields) (fun (field_name, field) ->
begin
let found = (match (expansion (field) (expanding)) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
fields' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 253) *)
(Rlist.append (!fields') ((field_name, found)));
()
end);
Ok (!fields')
end
with Early_return value -> value

(* port-suspect 4 long-function: 92 lines (Roc line 75) *)
let scanned_in (tokens : Kava_tokens.spanned Rlist.t) : (scanned, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 75) *)
let exception Early_return of (scanned, Lexer.fault) result in
try
begin
let depth = ref (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 76) *)
0) in
let at = ref (0) in
let written = ref (Rlist.empty) in
let starts = ref (Rlist.empty) in
let classes = ref (Rlist.empty) in
while (U64.is_lt (!at) ((Rlist.len (tokens)))) do
begin
let kind = (kind_at (tokens) (!at)) in
(match (kind, (kind_at (tokens) ((U64.plus (!at) (1))))) with
| (Lexer.Name ("class"), Lexer.Name (class_name)) -> (begin
classes := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 85) *)
(Rlist.append (!classes) (class_name));
()
end)
| _ -> (()));
(match (alias_name_at (tokens) (!at)) with
| Named (name) when (I64.is_eq (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 90) *)
0)) -> (begin
let read = (match (Kava_types.shape_at (tokens) ((U64.plus (!at) (3)))) with Ok value -> value | Error error -> raise (Early_return (Error error))) in
let refused = (fun index why ->
Error ((Kava_types.fault_at (tokens) (({ index = index; why = why } : Kava_types.fault_at_argument))))) in
(if not (Lexer.token_kind_is_eq ((kind_at (tokens) ((read : Kava_types.reading).next))) (Lexer.Punct (";"))) then (begin
raise (Early_return ((refused ((read : Kava_types.reading).next) ((Rstr.concat (("expected `;` to end the alias `" ^ (name) ^ "`: ")) (("write `type " ^ (name) ^ " = <type>;`")))))))
end));
(if (Rlist.contains ~eq:Rstr.is_eq (builtins) (name)) then (begin
raise (Early_return ((refused ((U64.plus (!at) (1))) ((Rstr.concat (("type: `" ^ (name) ^ "` is a builtin type, ")) ("so an alias can't be named it: name the alias otherwise"))))))
end));
(if (Rlist.any (!written) ((fun alias ->
(Rstr.is_eq ((alias).name) (name))))) then (begin
raise (Early_return ((refused ((U64.plus (!at) (1))) ((Rstr.concat (("type: a second alias `" ^ (name) ^ "`: an alias is declared once: ")) ("rename this one, or delete it"))))))
end));
written := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 120) *)
(Rlist.append (!written) (({ name = name; shape = (read : Kava_types.reading).shape; index = (U64.plus (!at) (1)) } : written)));
starts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 125) *)
(Rlist.append (!starts) (!at));
at := (U64.plus ((read : Kava_types.reading).next) (1));
()
end)
| _ -> (begin
depth := (match kind with
| Lexer.Punct ("(") -> ((I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 130) *)
1)))
| Lexer.Punct ("[") -> ((I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 131) *)
1)))
| Lexer.Punct ("{") -> ((I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 132) *)
1)))
| Lexer.Template_head (_) -> ((I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 133) *)
1)))
| Lexer.Punct (")") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 134) *)
(I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 134) *)
1)))
| Lexer.Punct ("]") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 135) *)
(I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 135) *)
1)))
| Lexer.Punct ("}") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 136) *)
(I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 136) *)
1)))
| Lexer.Template_tail (_) -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 137) *)
(I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 137) *)
1)))
| _ -> (!depth));
at := (U64.plus (!at) (1));
()
end))
end
done;
let aliases = ref (Rlist.empty) in
Rlist.iter (!written) (fun alias ->
begin
let refused = (fun why ->
Error ((Kava_types.fault_at (tokens) (({ index = (alias).index; why = why } : Kava_types.fault_at_argument))))) in
(if (Rlist.contains ~eq:Rstr.is_eq (!classes) ((alias).name)) then (begin
raise (Early_return ((refused (("type: `" ^ ((alias).name) ^ "` names both a class and an alias: rename one")))))
end));
let expanding = ({ written_aliases = !written; classes = !classes; owner = (alias).name; open_names = (Rlist.of_list [ (alias).name ]) } : expanding) in
(match (expansion ((alias).shape) (expanding)) with
| Ok (found) -> (begin
aliases := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 158) *)
(Rlist.append (!aliases) (({ name = (alias).name; shape = found } : Kava_types.alias)));
()
end)
| Error (why) -> (begin
raise (Early_return ((refused (why))))
end))
end);
Ok (({ aliases = !aliases; starts = !starts } : scanned))
end
with Early_return value -> value

let rec resolved_in (shape : Kava_types.shape) (aliases : Kava_types.alias Rlist.t) : Kava_types.shape =
(if (Rlist.is_empty (aliases)) then (begin
shape
end)
else (begin
(match shape with
| Kava_types.Instance (name) -> ((match (Rlist.find_first (aliases) ((fun alias ->
(Rstr.is_eq ((alias : Kava_types.alias).name) (name))))) with
| Ok (alias) -> ((alias : Kava_types.alias).shape)
| Error (No_match) -> (shape)))
| Kava_types.Items (inner) -> (Kava_types.Items ((resolved_in (inner) (aliases))))
| Kava_types.Record (fields) -> (begin
let resolve = (fun (field_name, field) ->
(field_name, (resolved_in (field) (aliases)))) in
Kava_types.Record ((Rlist.map (fields) (resolve)))
end)
| Kava_types.Keyed (key, value) -> (Kava_types.Keyed (key, (resolved_in (value) (aliases))))
| _ -> (shape))
end))

let type_alias (reader : Kava_state.state) : (Kava_state.state, Lexer.fault) result =
begin
let name = (Kava_state.one_line (reader) ((let evaluated_1 = (U64.plus ((reader : Kava_state.state).at) (1)) in
let evaluated_2 = (U64.plus ((reader : Kava_state.state).at) (2)) in
({ first = evaluated_1; past = evaluated_2 } : Kava_state.stretch)))) in
(if (((((reader : Kava_state.state).code) <> (Kava_state.Ordinary))) || ((not ((Rlist.contains ~eq:U64.is_eq ((reader : Kava_state.state).alias_starts) ((reader : Kava_state.state).at)))))) then (begin
Error ((Kava_state.fault_here (reader) (("type: an alias stands at the top level: move `type " ^ (name) ^ "` out of its block"))))
end)
else (let* tried_1 = (Kava_types.shape_at ((reader : Kava_state.state).tokens) ((U64.plus ((reader : Kava_state.state).at) (3)))) in
let read = tried_1 in
let past = (U64.plus ((read : Kava_types.reading).next) (1)) in
let cut = (Kava_state.deleted_in_both (reader) (({ first = (reader : Kava_state.state).at; past = past } : Kava_state.stretch))) in
Ok (({ (cut) with at = past } : Kava_state.state))))
end
