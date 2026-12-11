(* Generated from kava/roc/KavaOwnership.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type found = { moves : Lexer.source_position Rlist.t; appends : Kava_ownership_types.append Rlist.t; takes : Lexer.source_position Rlist.t; take_calls : Lexer.source_position Rlist.t }

type tree_of_argument = 
(* port-suspect 2 anonymous-union-type: named for the union tree_of takes as argument (Roc line 108) *)
Expects_as_code | Expects_cut

exception Fault of Lexer.fault

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let not_in_subset : Rstr.t = "the program without its additions is not in the JavaScript subset"

let blanked_text (reader : Kava_state.state) (expects : tree_of_argument) : Rstr.t =
begin
let cuts = (match expects with
| Expects_as_code -> ((Rlist.map ((reader : Kava_state.state).expects) ((fun expected ->
begin
let word = (Kava_state.token_at (reader) ((expected : Kava_state.expected).keyword)) in
(Edits.deletion ((reader : Kava_state.state).src) (({ start = (word : Kava_tokens.spanned).start; end_ = (word : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut)))
end))))
| Expects_cut -> ((Kava_state.expect_statements (reader)))) in
(match (Edits.blank_additions ((reader : Kava_state.state).src) ((Rlist.join ((Rlist.of_list [ (reader : Kava_state.state).strip_edits; (reader : Kava_state.state).tree_cuts; cuts ]))))) with
| Ok (text) -> (text)
| Error (Edits.Unblankable (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 144) *)
at)) -> (begin
let who = "KavaOwnership.blanked_text" in
(Crash.crash ((who) ^ ": strip mode's edit at byte " ^ ((U64.to_str (at))) ^ " writes text"))
end))
end

let tree_of (reader : Kava_state.state) (expects : tree_of_argument) : (Roc_shaped_ast.program, Lexer.fault) result =
begin
let blank = (blanked_text (reader) (expects)) in
(match (Roc_shaped_parser.program_of (blank) (Roc_shaped_ast.Core)) with
| Ok (parsed) -> (Ok (parsed))
| Error (fault) -> (Error (({ (fault) with why = ((not_in_subset) ^ ": " ^ ((fault : Lexer.fault).why)) } : Lexer.fault))))
end

(* port-suspect 4 long-function: 42 lines (Roc line 219) *)
let findings (tree : Roc_shaped_ast.program) (facts : Kava_ownership_types.facts) : found =
begin
let start = ({ path = Rlist.empty; gathered = ({ serial = 0; moves = Rlist.empty; appends = Rlist.empty; captured = Rlist.empty; callees = (Rdict.empty); matched = Rlist.empty; spent = Rlist.empty; takes = Rlist.empty; take_calls = Rlist.empty } : Kava_ownership_types.gathered); walk = ({ facts = facts; scopes = Rlist.empty; function_ = 0; declaring = false } : Kava_ownership_types.walk) } : Kava_ownership_types.flow) in
let out = (or_fault ((Kava_ownership_walk.block ~code:(tree) ~flow:(start)))) in
Rlist.iter ((facts : Kava_ownership_types.facts).parameters) (fun parameters ->
begin
let place = ({ line = (parameters : Kava_ownership_types.facts_parameters).line; column = (parameters : Kava_ownership_types.facts_parameters).column } : Lexer.source_position) in
(if (not ((Rlist.contains ~eq:Equality.token_place_is_eq (((out : Kava_ownership_types.out).gathered : Kava_ownership_types.gathered).matched) (place)))) then (begin
let line = (U64.to_str ((parameters : Kava_ownership_types.facts_parameters).line)) in
let unmatched = ("the parameters' holds at line " ^ (line) ^ " match no function") in
let why = ((unmatched) ^ ", a fault of kava's own") in
(raise (Fault (({ why = why; position = ({ line = (parameters : Kava_ownership_types.facts_parameters).line; column = (parameters : Kava_ownership_types.facts_parameters).column } : Lexer.source_position) } : Lexer.fault))))
end))
end);
({ moves = ((out : Kava_ownership_types.out).gathered : Kava_ownership_types.gathered).moves; appends = ((out : Kava_ownership_types.out).gathered : Kava_ownership_types.gathered).appends; takes = ((out : Kava_ownership_types.out).gathered : Kava_ownership_types.gathered).takes; take_calls = ((out : Kava_ownership_types.out).gathered : Kava_ownership_types.gathered).take_calls } : found)
end

let parameter_typing (parameter : Kava_state.typed_parameter) : Kava_ownership_types.parameter_typing =
begin
let typing = (match (parameter : Kava_state.typed_parameter).shape with
| Kava_checks.Typed (declared, _) -> (Kava_ownership_types.Typed (declared))
| Kava_checks.Untyped -> (Kava_ownership_types.Untyped)) in
({ name = (parameter : Kava_state.typed_parameter).name; shape = typing } : Kava_ownership_types.parameter_typing)
end

(* port-suspect 4 long-function: 51 lines (Roc line 154) *)
let found_in (reader : Kava_state.state) (tree : Roc_shaped_ast.program) : (found, Lexer.fault) result =
(match (begin
let placed = (fun index ->
begin
let here = (Kava_state.token_at (reader) (index)) in
({ line = (here : Kava_tokens.spanned).line; column = (here : Kava_tokens.spanned).column } : Lexer.source_position)
end) in
let facts = (let evaluated_1 = (Rlist.map ((reader : Kava_state.state).owned_declared) ((fun declared ->
begin
let here = (placed ((declared : Kava_state.state_owned_declared).index)) in
let is_this = (fun typed ->
(U64.is_eq ((typed : Kava_state.state_typed_names).index) ((declared : Kava_state.state_owned_declared).index))) in
let shape = (match (Rlist.find_first ((reader : Kava_state.state).typed_names) (is_this)) with
| Ok (typed) -> (Kava_ownership_types.Typed ((typed : Kava_state.state_typed_names).shape))
| Error (No_match) -> (Kava_ownership_types.Untyped)) in
({ line = (here : Lexer.source_position).line; column = (here : Lexer.source_position).column; fixed = (declared : Kava_state.state_owned_declared).fixed; shape = shape } : Kava_ownership_types.facts_owned)
end))) in
let evaluated_2 = (Rlist.map ((reader : Kava_state.state).parameter_holds) ((fun held ->
begin
let here = (placed ((held : Kava_state.parameter_holds).site)) in
let typed = (match (Rlist.find_first ((reader : Kava_state.state).signatures) ((fun signed ->
(U64.is_eq ((signed : Kava_state.typed_function).site) ((held : Kava_state.parameter_holds).site))))) with
| Ok (signed) -> ((signed : Kava_state.typed_function).parameters)
| Error (No_match) -> (Rlist.empty)) in
let shapes = (Rlist.map (typed) (parameter_typing)) in
({ line = (here : Lexer.source_position).line; column = (here : Lexer.source_position).column; holds = (held : Kava_state.parameter_holds).holds; shapes = shapes } : Kava_ownership_types.facts_parameters)
end))) in
let evaluated_3 = (Rlist.map ((reader : Kava_state.state).argument_holds) ((fun held ->
begin
let here = (placed ((held : Kava_state.state_argument_holds).index)) in
({ line = (here : Lexer.source_position).line; column = (here : Lexer.source_position).column; hold = (held : Kava_state.state_argument_holds).hold } : Kava_ownership_types.facts_arguments)
end))) in
({ owned = evaluated_1; parameters = evaluated_2; arguments = evaluated_3 } : Kava_ownership_types.facts)) in
(findings (tree) (facts))
end) with value -> Ok value | exception Fault error -> Error error)
