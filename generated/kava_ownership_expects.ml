(* Generated from kava/roc/KavaOwnershipExpects.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

(* port-suspect 4 long-function: 51 lines (Roc line 16) *)
let expects_read_only (reader : Kava_state.state) : (unit, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 16) *)
let exception Early_return of (unit, Lexer.fault) result in
try
begin
let writing_operators = (Rlist.of_list [ "="; "+="; "-="; "*="; "/="; "%="; "**="; "<<="; ">>="; ">>>="; "&="; "|="; "^="; "&&="; "||="; "??="; "++"; "--" ]) in
let changing_methods = Kava_ownership_holds.changing_methods in
Rlist.iter ((reader : Kava_state.state).expects) (fun expected ->
begin
let at = ref ((U64.plus ((expected : Kava_state.expected).keyword) (1))) in
while (U64.is_lt (!at) ((expected : Kava_state.expected).past)) do
begin
let is_called = (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) ((U64.plus (!at) (2)))) : Kava_tokens.spanned).kind) (Lexer.Punct ("("))) in
let is_changing = (fun 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 43) *)
method_ ->
((is_called) && ((Rlist.contains ~eq:Rstr.is_eq (changing_methods) (method_))))) in
let written = (match ((Kava_state.token_at (reader) (!at)) : Kava_tokens.spanned).kind with
| Lexer.Punct (operator) when (Rlist.contains ~eq:Rstr.is_eq (writing_operators) (operator)) -> (Some (("`" ^ (operator) ^ "`")))
| Lexer.Name (word) when (((Rstr.is_eq (word) ("own"))) || ((Rstr.is_eq (word) ("inout")))) -> (Some (("`" ^ (word) ^ "`")))
| (Lexer.Punct (".") | Lexer.Punct ("?.")) -> ((match ((Kava_state.token_at (reader) ((U64.plus (!at) (1)))) : Kava_tokens.spanned).kind with
| Lexer.Name (
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 48) *)
method_) when (is_changing (method_)) -> (begin
Some (("`." ^ (method_) ^ "(...)`, which changes what it is called on"))
end)
| _ -> (None)))
| _ -> (None)) in
(match written with
| Some (what) -> (begin
let why = ("an `expect` only reads, so it can't hold " ^ (what)) in
raise (Early_return (Error ((Kava_state.fault_here (({ (reader) with at = !at } : Kava_state.state)) (why)))))
end)
| None -> (()));
at := (U64.plus (!at) (1));
()
end
done;
()
end);
Ok (())
end
with Early_return value -> value
