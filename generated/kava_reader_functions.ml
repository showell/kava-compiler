(* Generated from kava/roc/KavaReaderFunctions.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc
open Try_syntax

type member = Plain | Constructor | Method

type placing = { contract_of : member; kind : Kava_state.function_kind; invariants : Kava_checks.clause Rlist.t; name : Rstr.t; site : int }

type clauses = { required : Kava_checks.clause Rlist.t; ensured : Kava_checks.clause Rlist.t; olds : Kava_checks.old Rlist.t; claims : Kava_state.claim Rlist.t; proved : Kava_state.proved_clause Rlist.t }

type costing = { contract : Kava_checks.contract; kind : Kava_state.function_kind; bound_to : Rstr.t; name : Rstr.t; claims : Kava_state.claim Rlist.t; proves_result : bool }

type proved_function = { site : int; name : Rstr.t; parameters : Kava_checks.parameter Rlist.t; clauses : Kava_state.proved_clause Rlist.t }

type with_holds_argument = 
(* port-suspect 2 anonymous-record-type: named for the record with_holds takes as argument (Roc line 51) *)
{ site : int; parameters : Kava_checks.parameter Rlist.t }

type olds_in_result = 
(* port-suspect 2 anonymous-record-type: named for the record olds_in takes as result (Roc line 89) *)
{ code : Rstr.t; olds : Kava_checks.old Rlist.t; count : int }

type with_body_closed_argument = 
(* port-suspect 2 anonymous-record-type: named for the record with_body_closed takes as argument (Roc line 236) *)
{ stretch : Kava_state.stretch; contract : Kava_checks.contract; cost_claims : Kava_state.costed Rlist.t }

type closed_body_argument = 
(* port-suspect 2 anonymous-record-type: named for the record closed_body takes as argument (Roc line 264) *)
{ costing : costing; open_ : int; closing : int; stretch : Kava_state.stretch }

type exit_edits_argument = 
(* port-suspect 2 anonymous-record-type: named for the record exit_edits takes as argument (Roc line 341) *)
{ exits : Rstr.t; closing : int; past : int }

type closed_body_untyped = 
(* port-suspect 2 anonymous-union-type: named for the union closed_body builds (Roc line 301) *)
Untyped

let bound_to (reader : Kava_state.state) (placing : placing) : Rstr.t =
begin
let kind = (fun 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 34) *)
at ->
((Kava_state.token_at (reader) (at)) : Kava_tokens.spanned).kind) in
let is_expression = (((((placing : placing).kind) = (Kava_state.Function))) && ((((Rstr.is_eq ((placing : placing).name) (""))) && ((U64.is_gte ((placing : placing).site) (2)))))) in

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 36) *)
let before = (U64.minus_saturated ((placing : placing).site) (1)) in
let is_assigned = (((Lexer.token_kind_is_eq ((kind ((placing : placing).site))) (Lexer.Name ("function")))) && ((Lexer.token_kind_is_eq ((kind (before))) (Lexer.Punct ("="))))) in
(if ((is_expression) && (is_assigned)) then (begin
(match (kind (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 39) *)
(U64.minus ((placing : placing).site) (2)))) with
| Lexer.Name (word) -> (word)
| _ -> (""))
end)
else (begin
""
end))
end

let with_holds (reader : Kava_state.state) (met : with_holds_argument) : Kava_state.state =
begin
(if (Rlist.all ((met : with_holds_argument).parameters) ((fun parameter ->
(((parameter : Kava_checks.parameter).hold) = (Kava_checks.Shared))))) then (begin
reader
end)
else (begin
let holds = (Rlist.map ((met : with_holds_argument).parameters) ((fun parameter ->
({ name = (match (parameter : Kava_checks.parameter).name with
| Kava_checks.Named (word) -> (word)
| Kava_checks.Patterned -> ("")); hold = (parameter : Kava_checks.parameter).hold } : Kava_state.parameter_hold)))) in
({ (reader) with parameter_holds = (Rlist.append ((reader : Kava_state.state).parameter_holds) (({ site = (met : with_holds_argument).site; holds = holds } : Kava_state.parameter_holds))) } : Kava_state.state)
end))
end

(* port-suspect 4 long-function: 42 lines (Roc line 94) *)
let olds_in (reader : Kava_state.state) (stretch : Kava_state.stretch) : olds_in_result =
begin
let first = (stretch : Kava_state.stretch).first in
let past = (stretch : Kava_state.stretch).past in
let pieces = ref (Rlist.empty) in
let olds = ref (Rlist.empty) in
let count = ref ((reader : Kava_state.state).olds) in
let at = ref (first) in
let last_end = ref (((Kava_state.token_at (reader) (first)) : Kava_tokens.spanned).start) in
while (U64.is_lt (!at) (past)) do
begin
let here = (Kava_state.token_at (reader) (!at)) in
let space = (if (((U64.is_gt ((here : Kava_tokens.spanned).start) (!last_end))) && ((U64.is_gt (!at) (first)))) then (begin
" "
end)
else (begin
""
end)) in
let is_called = (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) ((U64.plus (!at) (1)))) : Kava_tokens.spanned).kind) (Lexer.Punct ("("))) in
let is_field = (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) ((U64.minus_saturated (!at) (1)))) : Kava_tokens.spanned).kind) (Lexer.Punct ("."))) in
let is_old = (((Lexer.token_kind_is_eq ((here : Kava_tokens.spanned).kind) (Lexer.Name ("old")))) && (((is_called) && ((not (is_field)))))) in
(if is_old then (begin
let closing = (Kava_state.past_closing (reader) ((U64.plus (!at) (1)))) in
count := (U64.plus (!count) (1));
let local = ("$kava_old_" ^ ((U64.to_str (!count)))) in
olds := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 116) *)
(Rlist.append (!olds) (({ local = local; code = (Kava_state.one_line (reader) ((let evaluated_1 = (U64.plus (!at) (2)) in
let evaluated_2 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 118) *)
(U64.minus (closing) (1)) in
({ first = evaluated_1; past = evaluated_2 } : Kava_state.stretch)))) } : Kava_checks.old)));
pieces := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 120) *)
(Rlist.append (!pieces) (((space) ^ (local))));
last_end := ((Kava_state.token_at (reader) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 121) *)
(U64.minus (closing) (1)))) : Kava_tokens.spanned).end_;
at := closing;
()
end)
else (begin
let piece = (Kava_state.one_line (reader) (({ first = !at; past = (U64.plus (!at) (1)) } : Kava_state.stretch))) in
pieces := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 125) *)
(Rlist.append (!pieces) (((space) ^ (piece))));
last_end := (here : Kava_tokens.spanned).end_;
at := (U64.plus (!at) (1));
()
end))
end
done;
({ code = (Rstr.join_with (!pieces) ("")); olds = !olds; count = !count } : olds_in_result)
end

let with_contracted (reader : Kava_state.state) (met : proved_function) : Kava_state.state =
begin
(if (Rlist.is_empty ((met).clauses)) then (begin
reader
end)
else (begin
let parameters = (Rlist.map ((met : proved_function).parameters) ((fun parameter ->
({ name = (match (parameter : Kava_checks.parameter).name with
| Kava_checks.Named (word) -> (word)
| Kava_checks.Patterned -> ("")); shape = (parameter : Kava_checks.parameter).shape } : Kava_state.contracted_parameters)))) in
let contracted = ({ site = (met : proved_function).site; name = (met : proved_function).name; parameters = parameters; clauses = (met).clauses } : Kava_state.contracted) in
({ (reader) with contracted_functions = (Rlist.append ((reader : Kava_state.state).contracted_functions) (contracted)) } : Kava_state.state)
end))
end

let result_named : Rstr.t = (Rstr.concat ("`result` names the value an `ensures` or a result's type checks:") (" rename this variable"))

let result_kept_apart (reader : Kava_state.state) (stretch : Kava_state.stretch) : (unit, Lexer.fault) result =
begin
let is_inside = (fun met ->
(((U64.is_gte ((met : Kava_state.use).index) ((stretch : Kava_state.stretch).first))) && ((U64.is_lt ((met : Kava_state.use).index) ((stretch : Kava_state.stretch).past))))) in
let is_variable = (fun met ->
(((((met : Kava_state.use).code) <> (Kava_state.Clausal))) && ((((((met : Kava_state.use).role) <> (Kava_state.Field))) && ((((met : Kava_state.use).role) <> (Kava_state.Field_written))))))) in
let is_result = (fun met ->
(((is_inside (met))) && ((is_variable (met))))) in
let named = (Rlist.find_first ((reader : Kava_state.state).results_named) (is_result)) in
(match named with
| Ok (met) -> (Error (({ why = result_named; position = ({ line = (met : Kava_state.use).line; column = (met : Kava_state.use).column } : Lexer.source_position) } : Lexer.fault)))
| Error (No_match) -> (Ok (())))
end

let cost_claims_of (costing : costing) (body : Kava_state.costed_body) : Kava_state.costed Rlist.t =
begin
let contract = (costing : costing).contract in
(Rlist.map ((costing : costing).claims) ((fun claim ->
({ name = (costing : costing).name; claim = claim; body = body; kind = (costing : costing).kind; parameters = (contract : Kava_checks.contract).parameters; result_said = (((contract : Kava_checks.contract).result) <> ((Kava_checks.Untyped : Kava_checks.contract_result))); bound_to = (costing).bound_to } : Kava_state.costed))))
end

let with_body_closed (reader : Kava_state.state) (closing : with_body_closed_argument) : Kava_state.state =
({ (reader) with frames = (Rlist.drop_last ((reader : Kava_state.state).frames) (1)); bodies = (Rlist.append ((reader : Kava_state.state).bodies) ((closing : with_body_closed_argument).stretch)); bodies_typed = (Rlist.append ((reader : Kava_state.state).bodies_typed) (({ first = ((closing : with_body_closed_argument).stretch : Kava_state.stretch).first; past = ((closing : with_body_closed_argument).stretch : Kava_state.stretch).past; typed = (match ((closing : with_body_closed_argument).contract : Kava_checks.contract).result with
| Kava_checks.Untyped -> (false)
| _ -> (true)) } : Kava_state.typed_body))); cost_claims = (Rlist.concat ((reader : Kava_state.state).cost_claims) ((closing).cost_claims)) } : Kava_state.state)

let exit_edits (returns : Kava_state.return_site Rlist.t) ~exits:(exits) ~closing:(closing) ~past:(past) : Edits.edit Rlist.t =
begin
let edits = (Rlist.empty) in
let edits = Rlist.fold_left (fun edits site ->
begin
let value = (match (site : Kava_state.return_site).returned with
| Kava_state.Valued -> ("")
| Kava_state.Bare -> (" undefined")) in
let edits = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 353) *)
(Rlist.append (edits) (({ start = (site : Kava_state.return_site).keyword_start; end_ = (site : Kava_state.return_site).keyword_end; text = ("{ const result =" ^ (value)) } : Edits.edit))) in
let edits = (match (site : Kava_state.return_site).ending with
| Kava_state.Semicolon (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 359) *)
at) -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 359) *)
(Rlist.append (edits) ((Edits.insertion (at) ((" " ^ (exits) ^ " return result; }"))))))
| Kava_state.No_semicolon (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 360) *)
at) -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 360) *)
(Rlist.append (edits) ((Edits.insertion (at) (("; " ^ (exits) ^ " return result; }"))))))) in
edits
end) edits (returns) in
let ends_in_return = (match (Rlist.last (returns)) with
| Ok (site) -> ((U64.is_eq ((site : Kava_state.return_site).next_token) (past)))
| Error (List_was_empty) -> (false)) in
(if ends_in_return then (begin
edits
end)
else (begin
(Rlist.append (edits) ((Edits.insertion (closing) (("{ const result = undefined; " ^ (exits) ^ " } ")))))
end))
end

(* port-suspect 4 long-function: 65 lines (Roc line 270) *)
let closed_body (closed : Kava_state.state) ~costing:(costing) ~open_:(
(* port-suspect 1 keyword-rename: open is an OCaml keyword (Roc line 270) *)
open_) ~closing:(closing) ~stretch:(stretch) : (Kava_state.state, Lexer.fault) result =
begin
let contract = (costing : costing).contract in
let returns = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 272) *)
(match (Rlist.last ((closed : Kava_state.state).frames)) with Ok value -> value | Error _ -> Rlist.empty) in
let claimed = (cost_claims_of (costing) ((Kava_state.Framed { open_ = open_; close = closing }))) in
let declared = (if (Rstr.is_eq ((costing : costing).name) ("")) then (begin
(closed : Kava_state.state).functions
end)
else (begin
(Rlist.append ((closed : Kava_state.state).functions) (({ name = (costing : costing).name; first = (stretch : Kava_state.stretch).first; past = (stretch : Kava_state.stretch).past } : Kava_state.state_functions)))
end)) in
let guards = (if (Rstr.is_eq ((costing : costing).name) ("")) then (begin
Rlist.empty
end)
else (begin
(Kava_checks.edge_guards (contract))
end)) in
let edge_guards = (if (Rlist.is_empty (guards)) then (begin
(closed : Kava_state.state).edge_guards
end)
else (begin
(Rlist.append ((closed : Kava_state.state).edge_guards) (({ name = (costing : costing).name; guards = guards } : Kava_state.edge_guarded)))
end)) in
let entered_contract = (if (Rstr.is_eq ((costing : costing).name) ("")) then (begin
contract
end)
else (begin
let untyped = (fun parameter ->
({ (parameter) with shape = (Kava_checks.Untyped : Kava_checks.parameter_shape) } : Kava_checks.parameter)) in
({ (contract) with parameters = (Rlist.map ((contract : Kava_checks.contract).parameters) (untyped)) } : Kava_checks.contract)
end)) in
let framed = ({ ((with_body_closed (closed) (({ stretch = stretch; contract = contract; cost_claims = claimed } : with_body_closed_argument)))) with functions = declared; edge_guards = edge_guards } : Kava_state.state) in
let entry = (Kava_checks.entry_checks ((framed : Kava_state.state).file) (entered_contract)) in
let exits = (Kava_checks.exit_checks ((framed : Kava_state.state).file) (contract)) in
let entered = (if (Rstr.is_eq (entry) ("")) then (begin
Rlist.empty
end)
else (begin
(Rlist.of_list [ (Edits.insertion (open_) ((" " ^ (entry)))) ])
end)) in
(if (Rstr.is_eq (exits) ("")) then (begin
let* () = (if (costing).proves_result then (begin
let* tried_1 = (result_kept_apart (framed) (stretch)) in
Ok (tried_1)
end)
else Ok ()) in
Ok ((Kava_state.with_edits (framed) (({ strip_edits = Rlist.empty; checked_edits = entered } : Kava_state.with_edits_argument))))
end)
else (begin
let* tried_2 = (result_kept_apart (framed) (stretch)) in
tried_2;
let edits = (Rlist.concat (entered) ((exit_edits (returns) ~exits:(exits) ~closing:(closing) ~past:((stretch : Kava_state.stretch).past)))) in
Ok ((Kava_state.with_edits (framed) (({ strip_edits = Rlist.empty; checked_edits = edits } : Kava_state.with_edits_argument))))
end))
end
