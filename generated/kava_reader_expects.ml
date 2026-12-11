(* Generated from kava/roc/KavaReaderExpects.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type joined_line_error = 
(* port-suspect 2 anonymous-union-type: named for the union joined_line takes as error (Roc line 58) *)
Not_found

let expect_named : Rstr.t = (Rstr.concat ("`expect` is kava's: it states an example at the top level (`expect e;`), ") ("so a name can't be `expect`: rename it"))

let is_expect_start (kind : Lexer.token_kind) : bool =
begin
let is_joining = (((Lexer.token_kind_is_eq (kind) (Lexer.Punct ("(")))) || ((((Lexer.token_kind_is_eq (kind) (Lexer.Punct ("[")))) || ((Lexer.token_kind_is_eq (kind) (Lexer.Punct ("-"))))))) in
(((Kava_reader_syntax.is_clause_start (kind))) || (is_joining))
end

let expect_misplaced (reader : Kava_state.state) : Lexer.fault =
begin
let next = ((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind in
(if (Lexer.token_kind_is_eq (next) (Lexer.Punct ("{"))) then (begin
(Kava_state.fault_here (reader) ((Rstr.concat ("`expect { ... }` blocks aren't supported: write `expect e;`, ") ("one boolean expression, at the program's top level"))))
end)
else ((if (is_expect_start (next)) then (begin
(Kava_state.fault_here (reader) ((Rstr.concat ("`expect` stands at the program's top level alone: ") ("move it out of its function or block"))))
end)
else (begin
(Kava_state.fault_here (reader) (expect_named))
end))))
end

let joined_line (reader : Kava_state.state) (first : int) : (int, joined_line_error) result =
begin
let depth = (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 60) *)
0) in
let at = (first) in
let rec loop_1 at depth =
(if (U64.is_lt (at) ((reader : Kava_state.state).at)) then (begin
let token = (Kava_state.token_at (reader) (at)) in
let is_joining = (match (token : Kava_tokens.spanned).kind with
| (Lexer.Punct ("(") | Lexer.Punct ("[") | Lexer.Punct ("+") | Lexer.Punct ("-")) -> (true)
| (Lexer.Template_whole (_) | Lexer.Template_head (_)) -> (true)
| _ -> (false)) in
(if (((U64.is_gt (at) (first))) && ((((I64.is_eq (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 69) *)
0))) && ((((Equality.break_is_eq ((token : Kava_tokens.spanned).before) (Lexer.New_line))) && (is_joining)))))) then (begin
Ok (at)
end)
else (let depth = (match (token : Kava_tokens.spanned).kind with
| (Lexer.Punct ("(") | Lexer.Punct ("[") | Lexer.Punct ("{")) -> ((I64.plus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 73) *)
1)))
| (Lexer.Punct (")") | Lexer.Punct ("]") | Lexer.Punct ("}")) -> ((I64.minus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 74) *)
1)))
| _ -> (depth)) in
let at = (U64.plus (at) (1)) in
(loop_1 (at) (depth))))
end)
else (Error (Not_found)))
in
loop_1 at depth
end

let expect_kept_apart (reader : Kava_state.state) : (unit, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 85) *)
let exception Early_return of (unit, Lexer.fault) result in
try
begin
let stated = (Rset.from_list ((Rlist.map ((reader : Kava_state.state).expects) ((fun expected ->
(expected : Kava_state.expected).keyword))))) in
let at = ref (0) in
let count = (Rlist.len ((reader : Kava_state.state).tokens)) in
while (U64.is_lt (!at) (count)) do
begin
(if (((Lexer.token_kind_is_eq (((Kava_state.token_at (reader) (!at)) : Kava_tokens.spanned).kind) (Lexer.Name ("expect")))) && ((not ((Rset.contains (stated) (!at)))))) then (begin

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 91) *)
let before = (if (U64.is_eq (!at) (0)) then (begin
Lexer.Punct (";")
end)
else (begin
((Kava_state.token_at (reader) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 94) *)
(U64.minus (!at) (1)))) : Kava_tokens.spanned).kind
end)) in
(if ((not (Lexer.token_kind_is_eq (before) (Lexer.Punct (".")))) && (not (Lexer.token_kind_is_eq (before) (Lexer.Punct ("?."))))) then (begin
raise (Early_return (Error ((Kava_state.fault_here (({ (reader) with at = !at } : Kava_state.state)) (expect_named)))))
end))
end));
at := ((!at) + (1));
()
end
done;
Ok (())
end
with Early_return value -> value
