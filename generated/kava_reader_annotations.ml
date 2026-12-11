(* Generated from kava/roc/KavaReaderAnnotations.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc
open Try_syntax

type declared = { name : Rstr.t; shape : Kava_types.shape; text : Rstr.t; line : int }

type written_signature = { site : int; parameters : Kava_checks.parameter Rlist.t; result : Kava_checks.contract_result }

type annotation_result = 
(* port-suspect 2 anonymous-record-type: named for the record annotation takes as result (Roc line 28) *)
{ shape : Kava_types.shape; text : Rstr.t }

type result_said_argument = 
(* port-suspect 2 anonymous-record-type: named for the record result_said takes as argument (Roc line 129) *)
{ site : int; name : Rstr.t; parameters : Kava_checks.parameter Rlist.t; result : Kava_checks.contract_result; is_constructor : bool }

let annotation (reader : Kava_state.state) (proved : bool) : (annotation_result Kava_reader_syntax.parsed, Lexer.fault) result =
begin
let* tried_1 = (Kava_types.shape_at ((reader : Kava_state.state).tokens) ((U64.plus ((reader : Kava_state.state).at) (1)))) in
let written = tried_1 in
let read = ({ (written) with shape = (Kava_typing_aliases.resolved_in ((written : Kava_types.reading).shape) ((reader : Kava_state.state).aliases)) } : Kava_types.reading) in
let text = (Kava_state.one_line (reader) (({ first = (U64.plus ((reader : Kava_state.state).at) (1)); past = (read : Kava_types.reading).next } : Kava_state.stretch))) in

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 36) *)
let at = (reader : Kava_state.state).at in
let ordinary = (((reader : Kava_state.state).code) = (Kava_state.Ordinary)) in
let cut = (Kava_state.deleted_in_both (reader) (({ first = at; past = (read : Kava_types.reading).next } : Kava_state.stretch))) in
let drafted = (if ((proved) && (ordinary)) then (begin
(cut : Kava_state.state).drafted
end)
else (begin
(Rlist.append ((cut : Kava_state.state).drafted) (({ what = ("a type (`: " ^ (text) ^ "`)"); index = at } : Kava_state.state_drafted)))
end)) in
Ok (({ reader = ({ (cut) with at = (read : Kava_types.reading).next; drafted = drafted } : Kava_state.state); parsed = ({ shape = (read : Kava_types.reading).shape; text = text } : annotation_result) } : _ Kava_reader_syntax.parsed))
end

(* port-suspect 4 long-function: 47 lines (Roc line 58) *)
let with_signature (reader : Kava_state.state) (met : written_signature) : Kava_state.state =
begin
let is_typed = (fun parameter ->
(match (parameter : Kava_checks.parameter).shape with
| Kava_checks.Typed (_, _) -> (true)
| Kava_checks.Untyped -> (false))) in
let has_result = (match (met : written_signature).result with
| Kava_checks.Typed (_, _, _) -> (true)
| Kava_checks.Void -> (true)
| Kava_checks.Untyped -> (false)) in
(if (((not (has_result))) && ((not ((Rlist.any ((met : written_signature).parameters) (is_typed)))))) then (begin
reader
end)
else (begin
let signature = ({ site = (met : written_signature).site; parameters = (Rlist.map ((met : written_signature).parameters) ((fun parameter ->
({ name = (match (parameter : Kava_checks.parameter).name with
| Kava_checks.Named (word) -> (word)
| Kava_checks.Patterned -> ("")); shape = (parameter : Kava_checks.parameter).shape; rest = (parameter : Kava_checks.parameter).rest } : Kava_state.typed_function_parameters)))); result = (match (met : written_signature).result with
| Kava_checks.Typed (shape, text, _) -> (Kava_state.Typed (shape, text))
| Kava_checks.Void -> (Kava_state.Void)
| Kava_checks.Untyped -> (Kava_state.Untyped)) } : Kava_state.typed_function) in
let typed = ref ((reader : Kava_state.state).typed_parameters) in
Rlist.iter ((met : written_signature).parameters) (fun parameter ->
begin
(match ((parameter : Kava_checks.parameter).name, (parameter : Kava_checks.parameter).shape) with
| (Kava_checks.Named (_), Kava_checks.Typed (shape, _)) -> (begin
typed := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 93) *)
(Rlist.append (!typed) (({ index = (parameter : Kava_checks.parameter).index; shape = shape } : Kava_state.state_typed_parameters)));
()
end)
| _ -> (()))
end);
({ (reader) with signatures = (Rlist.append ((reader : Kava_state.state).signatures) (signature)); typed_parameters = !typed } : Kava_state.state)
end))
end

let result_type (reader : Kava_state.state) : (Kava_checks.contract_result Kava_reader_syntax.parsed, Lexer.fault) result =
(if (((Kava_state.is_punct (reader) (":"))) && ((Lexer.token_kind_is_eq (((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind) (Lexer.Name ("void"))))) then (begin
let past = (U64.plus ((reader : Kava_state.state).at) (2)) in
let cut = (Kava_state.deleted_in_both (reader) (({ first = (reader : Kava_state.state).at; past = past } : Kava_state.stretch))) in
Ok (({ reader = ({ (cut) with at = past } : Kava_state.state); parsed = Kava_checks.Void } : _ Kava_reader_syntax.parsed))
end)
else ((if (Kava_state.is_punct (reader) (":")) then (begin
let line = ((Kava_state.token (reader)) : Kava_tokens.spanned).line in
let* tried_1 = (annotation (reader) (true)) in
let typed = tried_1 in
Ok (({ reader = (typed : _ Kava_reader_syntax.parsed).reader; parsed = (Kava_checks.Typed (((typed : _ Kava_reader_syntax.parsed).parsed : annotation_result).shape, ((typed : _ Kava_reader_syntax.parsed).parsed : annotation_result).text, line) : Kava_checks.contract_result) } : _ Kava_reader_syntax.parsed))
end)
else (begin
Ok (({ reader = reader; parsed = (Kava_checks.Untyped : Kava_checks.contract_result) } : _ Kava_reader_syntax.parsed))
end))))

(* port-suspect 4 long-function: 62 lines (Roc line 178) *)
let body_returns_closure (reader : Kava_state.state) : bool =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 178) *)
let exception Early_return of bool in
try
begin
(if (not ((Kava_state.is_punct (reader) ("{")))) then (begin
raise (Early_return (false))
end));
let past = (Kava_state.past_closing (reader) ((reader : Kava_state.state).at)) in
let kind_at = (fun index ->
((Kava_state.token_at (reader) (index)) : Kava_tokens.spanned).kind) in
let is_function_in = (fun first 
(* port-suspect 1 keyword-rename: end is an OCaml keyword (Roc line 184) *)
end_ ->
begin
let at = ref (first) in
let found = ref (false) in
while (((U64.is_lt (!at) (end_))) && ((not (!found)))) do
begin
let kind = (kind_at (!at)) in

(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 189) *)
let method_ = (((Lexer.token_kind_is_eq (kind) (Lexer.Punct (")")))) && ((Lexer.token_kind_is_eq ((kind_at ((U64.plus (!at) (1))))) (Lexer.Punct ("{"))))) in
found := (((Lexer.token_kind_is_eq (kind) (Lexer.Punct ("=>")))) || ((((Lexer.token_kind_is_eq (kind) (Lexer.Name ("function")))) || (method_))));
at := (U64.plus (!at) (1));
()
end
done;
!found
end) in
let is_arrow_from = (fun first ->
begin
let at = ref (first) in
let kind' = ref ((kind_at (!at))) in
let stops = (Rlist.of_list [ Lexer.Punct ("=>"); Lexer.Punct (";"); Lexer.Punct ("{"); Lexer.Punct ("}"); Lexer.End ]) in
while (not ((Rlist.contains ~eq:Lexer.token_kind_is_eq (stops) (!kind')))) do
begin
at := (U64.plus (!at) (1));
kind' := (kind_at (!at));
()
end
done;
(Lexer.token_kind_is_eq (!kind') (Lexer.Punct ("=>")))
end) in
let at = ref ((U64.plus ((reader : Kava_state.state).at) (1))) in
let depth = ref (1) in
while (U64.is_lt (!at) (past)) do
begin
depth := (match (kind_at (!at)) with
| Lexer.Punct ("{") -> ((U64.plus (!depth) (1)))
| Lexer.Punct ("}") -> ((U64.minus_saturated (!depth) (1)))
| _ -> (!depth));
(if (((U64.is_eq (!depth) (1))) && ((Lexer.token_kind_is_eq ((kind_at (!at))) (Lexer.Name ("return"))))) then (begin

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 224) *)
let after = (U64.plus (!at) (1)) in
let returned = (match (kind_at (after)) with
| Lexer.Name ("function") -> (true)
| Lexer.Name (_) -> ((Lexer.token_kind_is_eq ((kind_at ((U64.plus (after) (1))))) (Lexer.Punct ("=>"))))
| Lexer.Punct ("(") -> ((is_arrow_from ((Kava_state.past_closing (reader) (after)))))
| Lexer.Punct ("{") -> ((let evaluated_1 = (U64.plus (after) (1)) in
let evaluated_2 = (Kava_state.past_closing (reader) (after)) in
(is_function_in (evaluated_1) (evaluated_2))))
| _ -> (false)) in
(if returned then (begin
raise (Early_return (true))
end))
end));
at := (U64.plus (!at) (1));
()
end
done;
false
end
with Early_return value -> value

let result_said (reader : Kava_state.state) (met : result_said_argument) : (unit, Lexer.fault) result =
begin
let is_typed = (fun parameter ->
(match (parameter : Kava_checks.parameter).shape with
| Kava_checks.Typed (_, _) -> (true)
| Kava_checks.Untyped -> (false))) in
let is_unsaid = (match (met : result_said_argument).result with
| Kava_checks.Untyped -> (true)
| _ -> (false)) in
(if ((is_unsaid) && ((((not ((met).is_constructor))) && ((Rlist.any ((met : result_said_argument).parameters) (is_typed)))))) then (begin
let name = (match ((Kava_state.token_at (reader) ((met : result_said_argument).site)) : Kava_tokens.spanned).kind with
| _ when not (Rstr.is_eq ((met : result_said_argument).name) ("")) -> (("`" ^ ((met : result_said_argument).name) ^ "`"))
| Lexer.Name (word) when not (Rstr.is_eq (word) ("function")) -> (("`" ^ (word) ^ "`"))
| _ -> ("the function")) in
let unsaid = ("type: " ^ (name) ^ " has typed parameters and no result type") in
let why = (if (body_returns_closure (reader)) then (begin
(Rstr.join_with ((Rlist.of_list [ ((unsaid) ^ ": it returns a closure, a function value,"); "and Kava has no function type yet: keep the closure's state"; "in a record and pass it to named functions, as"; "`type State = { n: i32 }` with `function step(inout state: State): i32`" ])) (" "))
end)
else (begin
let said = "if it returns nothing, say so with `: void`; else give its result's type" in
((unsaid) ^ ": " ^ (said))
end)) in
Error ((Kava_state.fault_here (({ (reader) with at = (met : result_said_argument).site } : Kava_state.state)) (why)))
end)
else (begin
Ok (())
end))
end
