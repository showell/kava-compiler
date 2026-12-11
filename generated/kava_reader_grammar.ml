(* Generated from kava/roc/KavaReaderGrammar.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type declaration_statement_argument = 
(* port-suspect 2 anonymous-union-type: named for the union declaration_statement takes as argument (Roc line 207) *)
Let | Const

type contract_head_result = 
(* port-suspect 2 anonymous-record-type: named for the record contract_head takes as result (Roc line 679) *)
{ contract : Kava_checks.contract; claims : Kava_state.claim Rlist.t; proves_result : bool }

type contract_head_argument = 
(* port-suspect 2 anonymous-record-type: named for the record contract_head takes as argument (Roc line 671) *)
{ site : int; name : Rstr.t; parameters : Kava_checks.parameter Rlist.t; invariants : Kava_checks.clause Rlist.t; is_constructor : bool }

type arrow_rest_argument = 
(* port-suspect 2 anonymous-record-type: named for the record arrow_rest takes as argument (Roc line 743) *)
{ parameters : Kava_checks.parameter Rlist.t; stop : Kava_reader_syntax.stop; site : int }

type clause_result = 
(* port-suspect 2 anonymous-record-type: named for the record clause takes as result (Roc line 947) *)
{ clause : Kava_checks.clause; olds : Kava_checks.old Rlist.t }

type class_invariants_result = 
(* port-suspect 2 anonymous-record-type: named for the record class_invariants takes as result (Roc line 1385) *)
{ clause : Kava_checks.clause; first : int; past : int }

type member_argument = 
(* port-suspect 2 anonymous-record-type: named for the record member takes as argument (Roc line 1457) *)
{ invariants : Kava_checks.clause Rlist.t; class_name : Rstr.t }

type declared_field_argument = 
(* port-suspect 2 anonymous-record-type: named for the record declared_field takes as argument (Roc line 1537) *)
{ class_name : Rstr.t; name_index : int }

type jump_named_unlabelled = 
(* port-suspect 2 anonymous-union-type: named for the union jump builds (Roc line 135) *)
Rstr.t option

type ghost_statement_declared_undeclared = 
(* port-suspect 2 anonymous-union-type: named for the union ghost_statement builds (Roc line 1594) *)
declaration_statement_argument option

exception Fault of Lexer.fault

(* A result's value, or its Err raised as Fault. *)
let or_fault = function Ok value -> value | Error error -> raise (Fault error)

let jump (reader : Kava_state.state) : Kava_state.state =
begin
let next = (Kava_state.next_token (reader)) in
let label = (match (next : Kava_tokens.spanned).kind with
| Lexer.Name (word) when (Equality.break_is_eq ((next : Kava_tokens.spanned).before) (Lexer.Same_line)) -> (Some (word))
| _ -> (None)) in
(match label with
| Some (word) when (Kava_state.is_word (reader) ("continue")) -> (begin
let why = ("a labelled `continue` (`continue " ^ (word) ^ "`) jumps back across loops") in
let cost = "which costs every loop's optimizations" in
let fix = (Rstr.join_with ((Rlist.of_list [ "`break` out of the inner loop instead,"; "and if the outer loop's body goes on after it,"; "set a flag before the `break`"; "and test it there with a plain `continue`" ])) (" ")) in
(raise (Fault ((Kava_state.fault_here (reader) (((why) ^ ", " ^ (cost) ^ ": " ^ (fix)))))))
end)
| _ -> (();
let past = (Kava_state.advance (reader)) in
let labelled = (match label with
| Some (_) -> ((Kava_state.advance (past)))
| None -> (past)) in
(or_fault ((Kava_reader_syntax.statement_end (labelled))))))
end

let invariant_guards (invariants : Kava_checks.clause Rlist.t) (file : Rstr.t) : Rstr.t Rlist.t =
(Rlist.map (invariants) ((fun each ->
begin
(Kava_checks.guard ((each : Kava_checks.clause).code) (({ file = file; what = ("invariant " ^ ((each : Kava_checks.clause).text)); line = (each : Kava_checks.clause).line } : Kava_checks.failure)))
end)))

let rec statements (reader : Kava_state.state) : Kava_state.state =
begin
let reader' = (reader) in
let rec loop_1 reader' =
(if (((not ((Kava_state.is_punct (reader') ("}"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) then (begin
let reader' = (or_fault ((statement (reader')))) in
(loop_1 (reader'))
end)
else (reader'))
in
loop_1 reader'
end

(* port-suspect 4 long-function: 76 lines (Roc line 42) *)
and statement (reader : Kava_state.state) : (Kava_state.state, Lexer.fault) result =
(match (begin
let current = (Kava_state.token (reader)) in
let on_line = (Kava_state.is_next_on_line (reader)) in
let next_kind = ((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind in
(match (current : Kava_tokens.spanned).kind with
| Lexer.Punct ("{") -> ((block (reader)))
| Lexer.Punct (";") -> ((Kava_state.advance (reader)))
| Lexer.Name ("let") -> ((declaration_statement (reader) (Let)))
| Lexer.Name ("const") -> ((declaration_statement (reader) (Const)))
| Lexer.Name ("own") when ((on_line) && ((((Lexer.token_kind_is_eq (next_kind) (Lexer.Name ("let")))) || ((Lexer.token_kind_is_eq (next_kind) (Lexer.Name ("const"))))))) -> (begin
let marked = (or_fault ((Kava_reader_holds.owned_marked (reader)))) in
(declaration_statement ((Kava_state.advance (marked))) (Let))
end)
| Lexer.Name ("function") -> ((function_rest ((Kava_state.advance (reader)))))
| Lexer.Name ("class") -> ((class_rest ((Kava_state.advance (reader)))))
| Lexer.Name ("if") -> (begin
let tested = (parenthesized_expression ((Kava_state.advance (reader)))) in
let yes = (or_fault ((statement (tested)))) in
(if (Kava_state.is_word (yes) ("else")) then (begin
(or_fault ((statement ((Kava_state.advance (yes))))))
end)
else (begin
yes
end))
end)
| Lexer.Name ("while") -> (begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 70) *)
let at = (reader : Kava_state.state).at in
let tested = (parenthesized_expression ((Kava_state.advance (reader)))) in
(loop_rest (tested) (at))
end)
| Lexer.Name ("for") -> (begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 75) *)
let at = (reader : Kava_state.state).at in
let headed = (loop_head ((Kava_state.advance (reader)))) in
(loop_rest (headed) (at))
end)
| Lexer.Name ("do") -> ((do_while (reader)))
| Lexer.Name ("return") -> ((return_statement (reader)))
| Lexer.Name ("try") -> ((try_statement (reader)))
| Lexer.Name ("switch") -> ((switch_statement (reader)))
| Lexer.Name ("throw") -> (begin
let thrown = (or_fault ((expression ((Kava_state.advance (reader))) (Kava_reader_syntax.At_statement_end)))) in
(or_fault ((Kava_reader_syntax.statement_end (thrown))))
end)
| Lexer.Name ("break") -> ((jump (reader)))
| Lexer.Name ("continue") -> ((jump (reader)))
| Lexer.Name ("ghost") when ((on_line) && ((Kava_reader_syntax.is_ghost_start (next_kind)))) -> (begin
(ghost_statement (reader))
end)
| Lexer.Name ("size") when ((on_line) && ((Kava_reader_syntax.is_size_start (reader)))) -> (begin
(size_generator (reader))
end)
| Lexer.Name ("expect") -> ((raise (Fault ((Kava_reader_expects.expect_misplaced (reader))))))
| Lexer.Name ("type") when (Kava_typing_aliases.is_alias_start ((reader : Kava_state.state).tokens) ((reader : Kava_state.state).at)) -> (begin
(or_fault ((Kava_typing_aliases.type_alias (reader))))
end)
| Lexer.Name (word) when ((on_line) && ((((Kava_reader_syntax.is_clause_start (next_kind))) && ((Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "requires"; "ensures"; "invariant" ])) (word)))))) -> (begin
(raise (Fault ((Kava_state.fault_here (reader) ((Kava_reader_syntax.misplaced_clause (word)))))))
end)
| Lexer.Name ("cost") when (Kava_reader_claims.is_cost_start (reader)) -> (begin
(raise (Fault ((Kava_state.fault_here (reader) ((Kava_reader_syntax.misplaced_clause ("cost")))))))
end)
| Lexer.Name (word) when (((Lexer.token_kind_is_eq (next_kind) (Lexer.Punct (":")))) && ((not ((Kava_reader_syntax.is_keyword (word)))))) -> (begin
(or_fault ((statement ((Kava_state.advance ((Kava_state.advance (reader))))))))
end)
| _ -> (begin

(* port-suspect 1 keyword-rename: done is an OCaml keyword (Roc line 113) *)
let done_ = (or_fault ((expression (reader) (Kava_reader_syntax.At_statement_end)))) in
(or_fault ((Kava_reader_syntax.statement_end (done_))))
end))
end) with value -> Ok value | exception Fault error -> Error error)

and block (reader : Kava_state.state) : Kava_state.state =
begin
let opened = (or_fault ((Kava_state.expect_punct (reader) ("{")))) in
let inside = (statements (opened)) in
(or_fault ((Kava_state.expect_punct (inside) ("}"))))
end

and class_rest (reader : Kava_state.state) : Kava_state.state =
begin
let named = (Kava_reader_uses.bound_name (reader)) in
let class_name = (named : Kava_reader_uses.bound_name_result).name in
let reader' = ref ((named : Kava_reader_uses.bound_name_result).reader) in
(if (Kava_state.is_word (!reader') ("extends")) then (begin
reader' := (Kava_state.advance (!reader'));
while (((not ((Kava_state.is_punct (!reader') ("{"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (!reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) do
begin
reader' := (term (!reader') (Kava_reader_syntax.At_close));
()
end
done;
()
end));
let opened = (or_fault ((Kava_state.expect_punct (!reader') ("{")))) in
let invariants = (class_invariants (opened)) in
reader' := (invariants : _ Kava_reader_syntax.parsed).reader;
while (((not ((Kava_state.is_punct (!reader') ("}"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (!reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) do
begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1366) *)
let at = (!reader' : Kava_state.state).at in
let skipped = (Rlist.find_first ((invariants : _ Kava_reader_syntax.parsed).parsed) ((fun each ->
(U64.is_eq ((each).first) (at))))) in
reader' := (match skipped with
| Ok (each) -> (({ (!reader') with at = (each).past } : Kava_state.state))
| Error (No_match) -> ((member (!reader') ~invariants:((Rlist.map ((invariants : _ Kava_reader_syntax.parsed).parsed) ((fun each ->
(each : class_invariants_result).clause)))) ~class_name:(class_name))));
()
end
done;
(or_fault ((Kava_state.expect_punct (!reader') ("}"))))
end

(* port-suspect 4 long-function: 59 lines (Roc line 1394) *)
and class_invariants (reader : Kava_state.state) : class_invariants_result Rlist.t Kava_reader_syntax.parsed =
begin
let reader' = ref (reader) in
let found = ref (Rlist.empty) in
let at = ref ((reader : Kava_state.state).at) in
let depth = ref (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1398) *)
0) in
let starts_member = ref (true) in
while (((I64.is_gt (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1400) *)
0))) || (((not (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) (!at)) : Kava_tokens.spanned).kind) (Lexer.Punct ("}")))) && (not (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) (!at)) : Kava_tokens.spanned).kind) (Lexer.End)))))) do
begin
let here = (Kava_state.token_at (reader) (!at)) in
let next = (Kava_state.token_at (reader) ((U64.plus (!at) (1)))) in
let is_member_start = (((I64.is_eq (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1408) *)
0))) && (!starts_member)) in
let is_member_name = (Rlist.contains ~eq:Lexer.token_kind_is_eq ((Rlist.of_list [ Lexer.Punct ("("); Lexer.Punct ("="); Lexer.Punct (";"); Lexer.Punct ("}") ])) ((next : Kava_tokens.spanned).kind)) in
let is_keyword_on_line = (((Lexer.token_kind_is_eq ((here : Kava_tokens.spanned).kind) (Lexer.Name ("invariant")))) && ((Equality.break_is_eq ((next : Kava_tokens.spanned).before) (Lexer.Same_line)))) in
let is_clause = ((is_keyword_on_line) && ((not (is_member_name)))) in
let is_invariant = ((is_member_start) && (is_clause)) in
(if is_invariant then (begin
let read = (clause (({ (!reader') with at = !at } : Kava_state.state)) (Kava_reader_syntax.At_statement_end)) in
let past = (if (Kava_state.is_punct ((read : _ Kava_reader_syntax.parsed).reader) (";")) then (begin
(U64.plus (((read : _ Kava_reader_syntax.parsed).reader : Kava_state.state).at) (1))
end)
else (begin
((read : _ Kava_reader_syntax.parsed).reader : Kava_state.state).at
end)) in
let cut = (Kava_state.deleted_in_both ((read : _ Kava_reader_syntax.parsed).reader) (({ first = !at; past = past } : Kava_state.stretch))) in
reader' := ({ (cut) with at = (reader : Kava_state.state).at } : Kava_state.state);
found := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1427) *)
(Rlist.append (!found) (({ clause = ((read : _ Kava_reader_syntax.parsed).parsed : clause_result).clause; first = !at; past = past } : class_invariants_result)));
at := past;
starts_member := true;
()
end)
else (begin
depth := (match (here : Kava_tokens.spanned).kind with
| Lexer.Punct ("{") -> ((I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1436) *)
1)))
| Lexer.Punct ("(") -> ((I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1437) *)
1)))
| Lexer.Punct ("[") -> ((I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1438) *)
1)))
| Lexer.Template_head (_) -> ((I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1439) *)
1)))
| Lexer.Punct ("}") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 1440) *)
(I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1440) *)
1)))
| Lexer.Punct (")") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 1441) *)
(I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1441) *)
1)))
| Lexer.Punct ("]") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 1442) *)
(I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1442) *)
1)))
| Lexer.Template_tail (_) -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 1443) *)
(I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1443) *)
1)))
| _ -> (!depth));
let is_member_end = (((Lexer.token_kind_is_eq ((here : Kava_tokens.spanned).kind) (Lexer.Punct ("}")))) || ((Lexer.token_kind_is_eq ((here : Kava_tokens.spanned).kind) (Lexer.Punct (";"))))) in
starts_member := (((I64.is_eq (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 1447) *)
0))) && (is_member_end));
at := (U64.plus (!at) (1));
()
end))
end
done;
({ reader = !reader'; parsed = !found } : _ Kava_reader_syntax.parsed)
end

and clause (reader : Kava_state.state) (stop : Kava_reader_syntax.stop) : clause_result Kava_reader_syntax.parsed =
begin
let keyword = (Kava_state.token (reader)) in
let first = (U64.plus ((reader : Kava_state.state).at) (1)) in
let code = (reader : Kava_state.state).code in
let word = (Kava_state.one_line (reader) (({ first = (reader : Kava_state.state).at; past = (U64.plus ((reader : Kava_state.state).at) (1)) } : Kava_state.stretch))) in
let no_expression = ("`" ^ (word) ^ "` has no expression after it: write its condition") in
let empty = (Kava_state.fault_here (reader) (no_expression)) in
let read = (or_fault ((expression ((Kava_state.with_code ((Kava_state.advance (reader))) (Kava_state.Clausal))) (stop)))) in
(if (U64.is_eq ((read : Kava_state.state).at) (first)) then (begin
(raise (Fault (empty)))
end)
else (let olds = (Kava_reader_functions.olds_in (read) (({ first = first; past = (read : Kava_state.state).at } : Kava_state.stretch))) in
let value = ({ clause = ({ text = (Kava_state.one_line (read) (({ first = first; past = (read : Kava_state.state).at } : Kava_state.stretch))); code = (olds : Kava_reader_functions.olds_in_result).code; line = (keyword : Kava_tokens.spanned).line } : Kava_checks.clause); olds = (olds : Kava_reader_functions.olds_in_result).olds } : clause_result) in
let drafted = (Rlist.append ((read : Kava_state.state).drafted) (({ what = ("`" ^ (word) ^ "`"); index = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 976) *)
(U64.minus (first) (1)) } : Kava_state.state_drafted))) in
({ reader = ({ (read) with code = code; olds = (olds : Kava_reader_functions.olds_in_result).count; drafted = drafted } : Kava_state.state); parsed = value } : _ Kava_reader_syntax.parsed)))
end

and expression (reader : Kava_state.state) (stop : Kava_reader_syntax.stop) : (Kava_state.state, Lexer.fault) result =
(match (begin
let reader' = (reader) in
let first = ((reader : Kava_state.state).at) in
let rec loop_1 reader' =
(if (not ((Kava_reader_syntax.is_stopped (reader') (({ stop = stop; first = first } : Kava_reader_syntax.is_stopped_argument))))) then (begin
let reader' = (term (reader') (stop)) in
(loop_1 (reader'))
end)
else (reader'))
in
loop_1 reader'
end) with value -> Ok value | exception Fault error -> Error error)

(* port-suspect 4 long-function: 60 lines (Roc line 386) *)
and term (unrecorded : Kava_state.state) (stop : Kava_reader_syntax.stop) : Kava_state.state =
begin
let reader = (Kava_reader_uses.with_site (unrecorded)) in
let current = (Kava_state.token (reader)) in
let next = (Kava_state.next_token (reader)) in
let is_held = (((Kava_state.is_next_on_line (reader))) && ((Kava_reader_syntax.is_clause_start ((next : Kava_tokens.spanned).kind)))) in
(match (current : Kava_tokens.spanned).kind with
| Lexer.Punct ("(") -> ((parenthesis (reader) (stop)))
| Lexer.Punct ("[") -> ((array_literal (reader)))
| Lexer.Punct ("{") -> ((object_literal (reader)))
| Lexer.Template_head (_) -> ((template (reader)))
| Lexer.Name ("function") -> ((function_rest ((Kava_state.advance (reader)))))
| Lexer.Name ("class") -> ((class_rest ((Kava_state.advance (reader)))))
| Lexer.Name (word) when (((Lexer.token_kind_is_eq ((next : Kava_tokens.spanned).kind) (Lexer.Punct ("=>")))) && ((not ((Kava_reader_syntax.is_keyword (word)))))) -> (begin
let parameter = ({ name = Kava_checks.Named (word); shape = (Kava_checks.Untyped : Kava_checks.parameter_shape); hold = Kava_checks.Shared; rest = false; line = (current : Kava_tokens.spanned).line; index = (reader : Kava_state.state).at } : Kava_checks.parameter) in
let site = (reader : Kava_state.state).at in
let bound = (Kava_state.with_use (reader) (({ index = (reader : Kava_state.state).at; name = word; role = Kava_state.Bound } : Kava_state.with_use_argument))) in
(arrow_rest (({ (bound) with at = (U64.plus (site) (1)) } : Kava_state.state)) (({ parameters = (Rlist.of_list [ parameter ]); stop = stop; site = site } : arrow_rest_argument)))
end)
| Lexer.Name ("own") when ((is_held) && ((Lexer.token_kind_is_eq (((Kava_state.previous_token (reader)) : Kava_tokens.spanned).kind) (Lexer.Punct ("="))))) -> (begin
(or_fault ((Kava_reader_holds.assigned_handover (reader))))
end)
| Lexer.Name (word) when ((is_held) && ((Rlist.contains ~eq:Rstr.is_eq ((Rlist.of_list [ "own"; "lent"; "inout" ])) (word)))) -> (begin
(raise (Fault ((Kava_state.fault_here (reader) (("`" ^ (word) ^ "` goes before a parameter or a call's argument"))))))
end)
| Lexer.Name (word) when (Kava_reader_holds.is_held_opener (reader) (word)) -> (begin
(raise (Fault ((Kava_state.fault_here (reader) ((Kava_reader_holds.held_opener_fault (word) ((next : Kava_tokens.spanned).kind)))))))
end)
| Lexer.Name (word) when (Kava_reader_syntax.is_keyword (word)) -> ((Kava_state.advance (reader)))
| Lexer.Name (word) -> ((Kava_state.advance ((Kava_reader_uses.name_met (reader) (word)))))
| _ -> ((Kava_state.advance (reader))))
end

and array_literal (reader : Kava_state.state) : Kava_state.state =
begin
let reader' = ((Kava_state.advance (reader))) in
let rec loop_1 reader' =
(if (((not ((Kava_state.is_punct (reader') ("]"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) then (begin
let reader' = (if (Kava_state.is_punct (reader') (",")) then (begin
(Kava_state.advance (reader'))
end)
else ((if (Kava_state.is_punct (reader') ("...")) then (begin
(or_fault ((expression ((Kava_reader_uses.spread_met (reader'))) (Kava_reader_syntax.At_element_end))))
end)
else (begin
(or_fault ((Kava_reader_syntax.skip_comma ((or_fault ((expression (reader') (Kava_reader_syntax.At_element_end))))) ("]"))))
end)))) in
(loop_1 (reader'))
end)
else (let closed = (or_fault ((Kava_state.expect_punct (reader') ("]")))) in
(Kava_reader_uses.without_pattern_spreads (closed) ((reader : Kava_state.state).at))))
in
loop_1 reader'
end

(* port-suspect 4 long-function: 54 lines (Roc line 748) *)
and arrow_rest (unheld : Kava_state.state) (arrow_head : arrow_rest_argument) : Kava_state.state =
begin
let stop = (arrow_head).stop in
let head = (contract_head (unheld) (({ site = (arrow_head : arrow_rest_argument).site; name = ""; parameters = (arrow_head : arrow_rest_argument).parameters; invariants = Rlist.empty; is_constructor = false } : contract_head_argument))) in
let contract = ((head : _ Kava_reader_syntax.parsed).parsed).contract in
let costing = ({ contract = contract; kind = Kava_state.Arrow; bound_to = ""; name = ""; claims = ((head : _ Kava_reader_syntax.parsed).parsed).claims; proves_result = ((head : _ Kava_reader_syntax.parsed).parsed).proves_result } : Kava_reader_functions.costing) in
let arrow = (or_fault ((Kava_state.expect_punct ((head : _ Kava_reader_syntax.parsed).reader) ("=>")))) in
(if (Kava_state.is_punct (arrow) ("{")) then (begin
(function_body (arrow) (costing))
end)
else (begin
let first = (arrow : Kava_state.state).at in
let framed = ({ (arrow) with frames = (Rlist.append ((arrow : Kava_state.state).frames) (Rlist.empty)) } : Kava_state.state) in
let body = (or_fault ((expression (framed) (stop)))) in
let stretch = ({ first = first; past = (body : Kava_state.state).at } : Kava_state.stretch) in
let start = ((Kava_state.token_at (body) (first)) : Kava_tokens.spanned).start in

(* port-suspect 1 keyword-rename: end is an OCaml keyword (Roc line 778) *)
let end_ = ((Kava_state.previous_token (body)) : Kava_tokens.spanned).end_ in
let unframed = (Kava_reader_functions.cost_claims_of (costing) (Kava_state.Unframed)) in
let closed = (Kava_reader_functions.with_body_closed (body) (({ stretch = stretch; contract = contract; cost_claims = unframed } : Kava_reader_functions.with_body_closed_argument))) in
let entry = (Kava_checks.entry_checks ((closed : Kava_state.state).file) (contract)) in
let exits = (Kava_checks.exit_checks ((closed : Kava_state.state).file) (contract)) in
(if (((Rstr.is_eq (entry) (""))) && ((Rstr.is_eq (exits) ("")))) then (begin
closed
end)
else (begin
(or_fault ((Kava_reader_functions.result_kept_apart (closed) (stretch))));
let opened = (Edits.insertion (start) (("{ " ^ (entry) ^ " const result = ("))) in
let ended = (Edits.insertion (end_) (("); " ^ (exits) ^ " return result; }"))) in
let wrapped = ({ (closed) with body_wraps = (Rlist.append ((closed : Kava_state.state).body_wraps) (({ opened = opened; ended = ended } : Kava_state.state_body_wraps))) } : Kava_state.state) in
(match (closed : Kava_state.state).code with
| Kava_state.Clausal -> (closed)
| (Kava_state.Ordinary | Kava_state.Ghostly) -> (wrapped))
end))
end))
end

(* port-suspect 4 long-function: 52 lines (Roc line 687) *)
and contract_head (unheld : Kava_state.state) (head : contract_head_argument) : contract_head_result Kava_reader_syntax.parsed =
begin
let held = (Kava_reader_functions.with_holds (unheld) (({ site = (head : contract_head_argument).site; parameters = (head : contract_head_argument).parameters } : Kava_reader_functions.with_holds_argument))) in
let result = (or_fault ((Kava_reader_annotations.result_type (held)))) in
(or_fault ((Kava_reader_annotations.result_said ((result : _ Kava_reader_syntax.parsed).reader) (({ site = (head : contract_head_argument).site; name = (head).name; parameters = (head : contract_head_argument).parameters; result = (result : _ Kava_reader_syntax.parsed).parsed; is_constructor = (head).is_constructor } : Kava_reader_annotations.result_said_argument)))));
let clauses = (function_clauses ((Kava_reader_annotations.with_signature ((result : _ Kava_reader_syntax.parsed).reader) (({ site = (head : contract_head_argument).site; parameters = (head : contract_head_argument).parameters; result = (result : _ Kava_reader_syntax.parsed).parsed } : Kava_reader_annotations.written_signature))))) in
let contract = ({ parameters = (head : contract_head_argument).parameters; result = (result : _ Kava_reader_syntax.parsed).parsed; required = ((clauses : _ Kava_reader_syntax.parsed).parsed : Kava_reader_functions.clauses).required; ensured = ((clauses : _ Kava_reader_syntax.parsed).parsed : Kava_reader_functions.clauses).ensured; invariants = (head : contract_head_argument).invariants; olds = ((clauses : _ Kava_reader_syntax.parsed).parsed : Kava_reader_functions.clauses).olds } : Kava_checks.contract) in
let contracted = (Kava_reader_functions.with_contracted ((clauses : _ Kava_reader_syntax.parsed).reader) (({ site = (head : contract_head_argument).site; name = (head).name; parameters = (head : contract_head_argument).parameters; clauses = ((clauses : _ Kava_reader_syntax.parsed).parsed : Kava_reader_functions.clauses).proved } : Kava_reader_functions.proved_function))) in
({ reader = contracted; parsed = ({ contract = contract; claims = ((clauses : _ Kava_reader_syntax.parsed).parsed : Kava_reader_functions.clauses).claims; proves_result = (Rlist.any (((clauses : _ Kava_reader_syntax.parsed).parsed : Kava_reader_functions.clauses).proved) ((fun c ->
(((c : Kava_state.proved_clause).word) = (Kava_state.Ensures))))) } : contract_head_result) } : _ Kava_reader_syntax.parsed)
end

(* port-suspect 4 long-function: 46 lines (Roc line 895) *)
and function_clauses (reader : Kava_state.state) : Kava_reader_functions.clauses Kava_reader_syntax.parsed =
begin
let reader' = ref (reader) in
let clauses = ref (({ required = Rlist.empty; ensured = Rlist.empty; olds = Rlist.empty; claims = Rlist.empty; proved = Rlist.empty } : Kava_reader_functions.clauses)) in
while (Kava_reader_syntax.is_clause_word (((Kava_state.token (!reader')) : Kava_tokens.spanned).kind)) do
begin
(if (Kava_state.is_word (!reader') ("cost")) then (begin
(if (not ((Rlist.is_empty ((!clauses : Kava_reader_functions.clauses).claims)))) then (begin
(raise (Fault ((Kava_state.fault_here (!reader') ("a function takes one `cost` clause")))))
end));
let read = (cost_clause (!reader')) in
reader' := (read : _ Kava_reader_syntax.parsed).reader;
clauses := ({ (!clauses) with claims = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 905) *)
(Rlist.append ((!clauses : Kava_reader_functions.clauses).claims) ((read : _ Kava_reader_syntax.parsed).parsed)) } : Kava_reader_functions.clauses);
()
end)
else (begin
let is_ensures = (Kava_state.is_word (!reader') ("ensures")) in
let keyword_at = (!reader' : Kava_state.state).at in
let read = (clause (!reader') (Kava_reader_syntax.At_clause_end)) in
let deleted = (Kava_state.deleted_in_both ((read : _ Kava_reader_syntax.parsed).reader) (({ first = (!reader' : Kava_state.state).at; past = ((read : _ Kava_reader_syntax.parsed).reader : Kava_state.state).at } : Kava_state.stretch))) in
reader' := (if (((deleted : Kava_state.state).contracts) = (Kava_state.Proved)) then (begin
({ (deleted) with drafted = (Rlist.drop_last ((deleted : Kava_state.state).drafted) (1)) } : Kava_state.state)
end)
else (begin
deleted
end));
let word = (if is_ensures then (begin
Kava_state.Ensures
end)
else (begin
Kava_state.Requires
end)) in
let proved_clause = ({ word = word; text = (((read : _ Kava_reader_syntax.parsed).parsed : clause_result).clause : Kava_checks.clause).text; at = keyword_at } : Kava_state.proved_clause) in
clauses := (if (((deleted : Kava_state.state).contracts) = (Kava_state.Proved)) then (begin
({ (!clauses) with proved = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 927) *)
(Rlist.append ((!clauses : Kava_reader_functions.clauses).proved) (proved_clause)) } : Kava_reader_functions.clauses)
end)
else ((if is_ensures then (begin
({ (!clauses) with ensured = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 931) *)
(Rlist.append ((!clauses : Kava_reader_functions.clauses).ensured) (((read : _ Kava_reader_syntax.parsed).parsed : clause_result).clause)); olds = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 932) *)
(Rlist.concat ((!clauses : Kava_reader_functions.clauses).olds) (((read : _ Kava_reader_syntax.parsed).parsed).olds)) } : Kava_reader_functions.clauses)
end)
else (begin
({ (!clauses) with required = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 935) *)
(Rlist.append ((!clauses : Kava_reader_functions.clauses).required) (((read : _ Kava_reader_syntax.parsed).parsed : clause_result).clause)) } : Kava_reader_functions.clauses)
end))));
()
end))
end
done;
({ reader = !reader'; parsed = !clauses } : _ Kava_reader_syntax.parsed)
end

(* port-suspect 4 long-function: 80 lines (Roc line 996) *)
and cost_clause (reader : Kava_state.state) : Kava_state.claim Kava_reader_syntax.parsed =
begin
let class_at = (U64.plus ((reader : Kava_state.state).at) (1)) in
let at_class = ({ (reader) with at = class_at } : Kava_state.state) in
let word = (match ((Kava_state.token (at_class)) : Kava_tokens.spanned).kind with
| Lexer.Name (named) -> (named)
| _ -> (begin
(raise (Fault ((Kava_state.fault_here (at_class) ((Kava_reader_claims.classes_named ("`cost` takes a class")))))))
end)) in
(if (Rstr.is_eq (word) ("O")) then (begin
(raise (Fault ((old_cost_port (reader)))))
end)
else (let named = (match (Kava_reader_claims.class_named (word)) with
| Some (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 1014) *)
class_) -> (class_)
| None -> (begin
(raise (Fault ((Kava_state.fault_here (at_class) ((Kava_reader_claims.classes_named (("`" ^ (word) ^ "` is no claim's class"))))))))
end)) in
let after_class = (Kava_state.advance (at_class)) in
let (past_size, over) = (match named with
| None -> (begin
(if (Kava_state.is_punct (after_class) ("(")) then (begin
(raise (Fault ((Kava_state.fault_here (after_class) ("`constant` takes no size: write `cost constant`")))))
end));
(after_class, Kava_state.Constant)
end)
| Some (
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 1037) *)
class_) -> (begin
let sized = (claim_size (after_class) (word)) in
let size = (match (Kava_cost_size.parse ((sized : _ Kava_reader_syntax.parsed).parsed)) with
| Ok (parsed) -> (parsed)
| Error (Kava_cost_size.Not_a_sum) -> (begin
let why = ("cost: " ^ ((Kava_cost_size.unread_text ((sized : _ Kava_reader_syntax.parsed).parsed)))) in
(raise (Fault ((Kava_state.fault_here (reader) (why)))))
end)) in
((sized : _ Kava_reader_syntax.parsed).reader, (Kava_state.Over { class_ = class_; size = size }))
end)) in
let is_drafted_claim = (match over with
| Kava_state.Over { class_ = 
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 1050) *)
class_; _ } -> ((Kava_reader_claims.is_drafted (class_)))
| Kava_state.Constant -> (false)) in
let cost_token = (Kava_state.token (reader)) in
let claim = ({ over = over; token = (reader : Kava_state.state).at; line = (cost_token : Kava_tokens.spanned).line; column = (cost_token : Kava_tokens.spanned).column } : Kava_state.claim) in
let carried = (or_fault ((Kava_reader_claims.carry (past_size) (({ first = (reader : Kava_state.state).at; past = (past_size : Kava_state.state).at; side = Edits.Spaces_before } : Kava_reader_claims.carrying))))) in
let drafted = (if is_drafted_claim then (begin
let what = ("a `cost " ^ (word) ^ "(...)` claim") in
({ (carried) with drafted = (Rlist.append ((carried : Kava_state.state).drafted) (({ what = what; index = class_at } : Kava_state.state_drafted))) } : Kava_state.state)
end)
else (begin
carried
end)) in
({ reader = drafted; parsed = claim } : _ Kava_reader_syntax.parsed)))
end

and claim_size (reader : Kava_state.state) (word : Rstr.t) : Rstr.t Kava_reader_syntax.parsed =
begin
let takes = ("`" ^ (word) ^ "` takes its size: `cost " ^ (word) ^ "(xs.length)`") in
(if (not ((Kava_state.is_punct (reader) ("(")))) then (begin
(raise (Fault ((Kava_state.fault_here (reader) (takes)))))
end)
else (let first = (U64.plus ((reader : Kava_state.state).at) (1)) in
let code = (reader : Kava_state.state).code in
let read = (or_fault ((expression ((Kava_state.with_code ((Kava_state.advance (reader))) (Kava_state.Clausal))) (Kava_reader_syntax.At_where_end)))) in
(if (U64.is_eq ((read : Kava_state.state).at) (first)) then (begin
(raise (Fault ((Kava_state.fault_here (read) (takes)))))
end)
else ((if (Kava_state.is_punct (read) (",")) then (begin
let summed = ("`cost " ^ (word) ^ "(xs.length + ys.length)`") in
(raise (Fault ((Kava_state.fault_here (read) (("a claim is over one size: write several as a sum, " ^ (summed)))))))
end)
else (let closed = (or_fault ((Kava_state.expect_punct (read) (")")))) in
let size = (Kava_state.one_line (read) (({ first = first; past = (read : Kava_state.state).at } : Kava_state.stretch))) in
({ reader = (Kava_state.with_code (closed) (code)); parsed = size } : _ Kava_reader_syntax.parsed)))))))
end

and old_cost_port (reader : Kava_state.state) : Lexer.fault =
begin
let port = (fun written ->
(Kava_state.fault_here (reader) (("`cost O(...)` is the old spelling of a claim: write " ^ (written))))) in
(if not (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) ((U64.plus ((reader : Kava_state.state).at) (2)))) : Kava_tokens.spanned).kind) (Lexer.Punct ("("))) then (begin
(port (Kava_reader_claims.enforced_spellings))
end)
else (let past_claim = (Kava_state.past_closing (reader) ((U64.plus ((reader : Kava_state.state).at) (2)))) in
let claim = (Kava_state.one_line (reader) ((let evaluated_1 = (U64.plus ((reader : Kava_state.state).at) (3)) in
let evaluated_2 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 1121) *)
(U64.minus (past_claim) (1)) in
({ first = evaluated_1; past = evaluated_2 } : Kava_state.stretch)))) in
let size = (old_size (reader) (past_claim)) in
(port ((Kava_reader_claims.ported_spelling (claim) (size))))))
end

and old_size (reader : Kava_state.state) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1129) *)
at : int) : Rstr.t =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 1129) *)
let exception Early_return of Rstr.t in
try
begin
(if not (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) (at)) : Kava_tokens.spanned).kind) (Lexer.Name ("where"))) then (begin
raise (Early_return ("size"))
end));
let at' = ref ((U64.plus (at) (1))) in
while (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) ((U64.plus (!at') (1)))) : Kava_tokens.spanned).kind) (Lexer.Punct ("="))) do
begin
let first = (U64.plus (!at') (2)) in
(match (expression (({ (reader) with at = first; code = Kava_state.Clausal } : Kava_state.state)) (Kava_reader_syntax.At_where_end)) with
| Ok (past) -> (begin
(if (Lexer.token_kind_is_eq (((Kava_state.token_at (reader) (!at')) : Kava_tokens.spanned).kind) (Lexer.Name ("n"))) then (begin
raise (Early_return ((Kava_state.one_line (reader) (({ first = first; past = (past : Kava_state.state).at } : Kava_state.stretch)))))
end));
(if (Kava_state.is_punct (past) (",")) then (begin
at' := (U64.plus ((past : Kava_state.state).at) (1));
()
end)
else (begin
raise (Early_return ("size"))
end))
end)
| Error (_) -> (begin
raise (Early_return ("size"))
end))
end
done;
"size"
end
with Early_return value -> value

and function_body (reader : Kava_state.state) (costing : Kava_reader_functions.costing) : Kava_state.state =
begin
let opened = (or_fault ((Kava_state.expect_punct (({ (reader) with frames = (Rlist.append ((reader : Kava_state.state).frames) (Rlist.empty)) } : Kava_state.state)) ("{")))) in

(* port-suspect 1 keyword-rename: open is an OCaml keyword (Roc line 1165) *)
let open_ = ((Kava_state.previous_token (opened)) : Kava_tokens.spanned).end_ in
let first = (opened : Kava_state.state).at in
let inside = (statements (opened)) in
let closing = (Kava_state.token (inside)) in
let closed = (or_fault ((Kava_state.expect_punct (inside) ("}")))) in
let stretch = ({ first = first; past = (inside : Kava_state.state).at } : Kava_state.stretch) in
(or_fault ((Kava_reader_functions.closed_body (closed) ~costing:(costing) ~open_:(open_) ~closing:((closing : Kava_tokens.spanned).start) ~stretch:(stretch))))
end

and function_rest (reader : Kava_state.state) : Kava_state.state =
begin
let site = (U64.minus_saturated ((reader : Kava_state.state).at) (1)) in
let named = (Kava_reader_uses.bound_name (reader)) in
(method_ ((named : Kava_reader_uses.bound_name_result).reader) (({ contract_of = Kava_reader_functions.Plain; kind = Kava_state.Function; invariants = Rlist.empty; name = (named : Kava_reader_uses.bound_name_result).name; site = site } : Kava_reader_functions.placing)))
end

(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 637) *)
and method_ (reader : Kava_state.state) (placing : Kava_reader_functions.placing) : Kava_state.state =
begin
let bound = (Kava_reader_functions.bound_to (reader) (placing)) in
let parameters = (parameter_list (reader)) in
let invariants = (match (placing : Kava_reader_functions.placing).contract_of with
| Kava_reader_functions.Plain -> (Rlist.empty)
| _ -> ((placing : Kava_reader_functions.placing).invariants)) in
let head = (contract_head ((parameters : _ Kava_reader_syntax.parsed).reader) (({ site = (placing : Kava_reader_functions.placing).site; name = (placing : Kava_reader_functions.placing).name; parameters = (parameters : _ Kava_reader_syntax.parsed).parsed; invariants = invariants; is_constructor = (((placing : Kava_reader_functions.placing).contract_of) = (Kava_reader_functions.Constructor)) } : contract_head_argument))) in
(function_body ((head : _ Kava_reader_syntax.parsed).reader) (({ contract = ((head : _ Kava_reader_syntax.parsed).parsed).contract; kind = (placing : Kava_reader_functions.placing).kind; bound_to = bound; name = (placing : Kava_reader_functions.placing).name; claims = ((head : _ Kava_reader_syntax.parsed).parsed).claims; proves_result = ((head : _ Kava_reader_syntax.parsed).parsed).proves_result } : Kava_reader_functions.costing)))
end

(* port-suspect 4 long-function: 79 lines (Roc line 809) *)
and parameter_list (reader : Kava_state.state) : Kava_checks.parameter Rlist.t Kava_reader_syntax.parsed =
begin
let reader' = ref ((or_fault ((Kava_state.expect_punct (reader) ("("))))) in
let parameters = (Rlist.empty) in
let rec loop_1 parameters =
(if (((not ((Kava_state.is_punct (!reader') (")"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (!reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) then (begin
let first = (Kava_state.token (!reader')) in
let is_hold_word = (((Kava_state.is_word (!reader') ("own"))) || ((((Kava_state.is_word (!reader') ("lent"))) || ((Kava_state.is_word (!reader') ("inout")))))) in
let held_kind = ((Kava_state.next_token (!reader')) : Kava_tokens.spanned).kind in
let is_pattern = (Rlist.contains ~eq:Lexer.token_kind_is_eq ((Rlist.of_list [ Lexer.Punct ("{"); Lexer.Punct ("["); Lexer.Punct ("...") ])) (held_kind)) in
let is_binding = (((Kava_reader_syntax.is_clause_start (held_kind))) || (is_pattern)) in
let is_held = ((is_hold_word) && ((((Kava_state.is_next_on_line (!reader'))) && (is_binding)))) in
let hold = (if (not (is_held)) then (begin
Kava_checks.Shared
end)
else ((if (Kava_state.is_word (!reader') ("own")) then (begin
Kava_checks.Owned
end)
else ((if (Kava_state.is_word (!reader') ("inout")) then (begin
Kava_checks.In_out
end)
else (begin
Kava_checks.Lent
end)))))) in
(if is_held then (begin
let cut = (Edits.deletion ((!reader' : Kava_state.state).src) (({ start = (first : Kava_tokens.spanned).start; end_ = (first : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut))) in
reader' := (Kava_state.advance ((Kava_state.with_edits (!reader') (({ strip_edits = (Rlist.of_list [ cut ]); checked_edits = (Rlist.of_list [ cut ]) } : Kava_state.with_edits_argument)))));
()
end));
let is_rest = (Kava_state.is_punct (!reader') ("...")) in
(if is_rest then (begin
reader' := (Kava_state.advance (!reader'));
()
end));
let name = (match ((Kava_state.token (!reader')) : Kava_tokens.spanned).kind with
| Lexer.Name (word) -> (Kava_checks.Named (word))
| _ -> (Kava_checks.Patterned)) in
(if ((((name) = (Kava_checks.Patterned))) && (((((hold) = (Kava_checks.In_out))) || (((hold) = (Kava_checks.Lent)))))) then (begin
let word = (if ((hold) = (Kava_checks.In_out)) then ("inout")
else ("lent")) in
(raise (Fault ((Kava_state.fault_here (!reader') (("`" ^ (word) ^ "` goes before a parameter's name, not a pattern"))))))
end)
else (let line = ((Kava_state.token (!reader')) : Kava_tokens.spanned).line in
let name_index = (!reader' : Kava_state.state).at in
reader' := (binding (!reader'));
let shape = (if (Kava_state.is_punct (!reader') (":")) then (begin
let typed = (or_fault ((Kava_reader_annotations.annotation (!reader') (((name) <> (Kava_checks.Patterned)))))) in
reader' := (typed : _ Kava_reader_syntax.parsed).reader;
(Kava_checks.Typed (((typed : _ Kava_reader_syntax.parsed).parsed : Kava_reader_annotations.annotation_result).shape, ((typed : _ Kava_reader_syntax.parsed).parsed : Kava_reader_annotations.annotation_result).text) : Kava_checks.parameter_shape)
end)
else (begin
(Kava_checks.Untyped : Kava_checks.parameter_shape)
end)) in
reader' := (binding_default (!reader'));
reader' := (or_fault ((Kava_reader_syntax.skip_comma (!reader') (")"))));
let parameters = (Rlist.append (parameters) (({ name = name; shape = shape; hold = hold; rest = is_rest; line = line; index = name_index } : Kava_checks.parameter))) in
(loop_1 (parameters))))
end)
else (({ reader = (or_fault ((Kava_state.expect_punct (!reader') (")")))); parsed = parameters } : _ Kava_reader_syntax.parsed)))
in
loop_1 parameters
end

and binding (reader : Kava_state.state) : Kava_state.state =
(match ((Kava_state.token (reader)) : Kava_tokens.spanned).kind with
| Lexer.Name (word) when (not ((Kava_reader_syntax.is_keyword (word)))) -> ((Kava_state.advance ((Kava_state.with_use (reader) (({ index = (reader : Kava_state.state).at; name = word; role = Kava_state.Bound } : Kava_state.with_use_argument))))))
| Lexer.Punct ("[") -> ((array_pattern ((Kava_state.advance (reader)))))
| Lexer.Punct ("{") -> ((object_pattern ((Kava_state.advance (reader)))))
| _ -> ((raise (Fault ((Kava_state.fault_here (reader) (("expected a name or a pattern, found " ^ ((Kava_state.spelling (reader) ((reader : Kava_state.state).at)))))))))))

and array_pattern (reader : Kava_state.state) : Kava_state.state =
begin
let reader' = ref (reader) in
while (((not ((Kava_state.is_punct (!reader') ("]"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (!reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) do
begin
(if (Kava_state.is_punct (!reader') (",")) then (begin
reader' := (Kava_state.advance (!reader'));
()
end)
else (begin
let spread = (if (Kava_state.is_punct (!reader') ("...")) then (begin
(Kava_state.advance (!reader'))
end)
else (begin
!reader'
end)) in
reader' := (binding_default ((binding (spread))));
reader' := (or_fault ((Kava_reader_syntax.skip_comma (!reader') ("]"))));
()
end))
end
done;
(or_fault ((Kava_state.expect_punct (!reader') ("]"))))
end

and binding_default (reader : Kava_state.state) : Kava_state.state =
(if (Kava_state.is_punct (reader) ("=")) then (begin
(or_fault ((expression ((Kava_state.advance (reader))) (Kava_reader_syntax.At_element_end))))
end)
else (begin
reader
end))

and object_pattern (reader : Kava_state.state) : Kava_state.state =
begin
let reader' = (reader) in
let rec loop_1 reader' =
(if (((not ((Kava_state.is_punct (reader') ("}"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) then (begin
let reader' = (if (Kava_state.is_punct (reader') ("...")) then (begin
(binding ((Kava_state.advance (reader'))))
end)
else ((if (Lexer.token_kind_is_eq (((Kava_state.next_token (reader')) : Kava_tokens.spanned).kind) (Lexer.Punct (":"))) then (begin
(binding ((Kava_state.advance ((Kava_state.advance (reader'))))))
end)
else ((if (Kava_state.is_punct (reader') ("[")) then (begin
let keyed = (array_literal (reader')) in
(binding ((or_fault ((Kava_state.expect_punct (keyed) (":"))))))
end)
else (begin
(binding (reader'))
end)))))) in
let reader' = (binding_default (reader')) in
let reader' = (or_fault ((Kava_reader_syntax.skip_comma (reader') ("}")))) in
(loop_1 (reader'))
end)
else ((or_fault ((Kava_state.expect_punct (reader') ("}"))))))
in
loop_1 reader'
end

(* port-suspect 4 long-function: 56 lines (Roc line 558) *)
and object_literal (reader : Kava_state.state) : Kava_state.state =
begin
let reader' = ((Kava_state.advance (reader))) in
let rec loop_1 reader' =
(if (((not ((Kava_state.is_punct (reader') ("}"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) then (begin
let current = (Kava_state.token (reader')) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 562) *)
let after = ((Kava_state.next_token (reader')) : Kava_tokens.spanned).kind in
let placing = ({ contract_of = Kava_reader_functions.Plain; kind = Kava_state.Method; invariants = Rlist.empty; name = ""; site = (reader' : Kava_state.state).at } : Kava_reader_functions.placing) in
let reader' = (if (Kava_state.is_punct (reader') ("...")) then (begin
(or_fault ((expression ((Kava_reader_uses.spread_met (reader'))) (Kava_reader_syntax.At_element_end))))
end)
else ((if (Lexer.token_kind_is_eq (after) (Lexer.Punct (":"))) then (begin
(or_fault ((expression ((Kava_state.advance ((Kava_state.advance (reader'))))) (Kava_reader_syntax.At_element_end))))
end)
else ((if (Lexer.token_kind_is_eq (after) (Lexer.Punct ("("))) then (begin
(method_ ((Kava_state.advance (reader'))) (placing))
end)
else ((if (Kava_state.is_punct (reader') ("[")) then (begin
let keyed = (array_literal (reader')) in
(if (Kava_state.is_punct (keyed) ("(")) then (begin
(method_ (keyed) (placing))
end)
else (begin
(or_fault ((expression ((or_fault ((Kava_state.expect_punct (keyed) (":"))))) (Kava_reader_syntax.At_element_end))))
end))
end)
else (begin
(match (current : Kava_tokens.spanned).kind with
| Lexer.Name (word) -> ((binding_default ((Kava_state.advance ((Kava_state.with_use (reader') (({ index = (reader' : Kava_state.state).at; name = word; role = Kava_state.Shorthand } : Kava_state.with_use_argument))))))))
| _ -> (begin
let found = (Kava_state.spelling (reader') ((reader' : Kava_state.state).at)) in
(raise (Fault ((Kava_state.fault_here (reader') (("expected a property, found " ^ (found)))))))
end))
end)))))))) in
let reader' = (or_fault ((Kava_reader_syntax.skip_comma (reader') ("}")))) in
(loop_1 (reader'))
end)
else (let closed = (or_fault ((Kava_state.expect_punct (reader') ("}")))) in
(Kava_reader_uses.without_pattern_spreads (closed) ((reader : Kava_state.state).at))))
in
loop_1 reader'
end

and parenthesis (reader : Kava_state.state) (stop : Kava_reader_syntax.stop) : Kava_state.state =
begin

(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 451) *)
let before = ((Kava_state.previous_token (reader)) : Kava_tokens.spanned).kind in
let is_callee = (((U64.is_gt ((reader : Kava_state.state).at) (0))) && ((Kava_reader_syntax.is_callee_end (before)))) in
(if (Kava_reader_syntax.is_arrow (reader)) then (begin
let site = (reader : Kava_state.state).at in
let parameters = (parameter_list (reader)) in
(arrow_rest ((parameters : _ Kava_reader_syntax.parsed).reader) (({ parameters = (parameters : _ Kava_reader_syntax.parsed).parsed; stop = stop; site = site } : arrow_rest_argument)))
end)
else ((if is_callee then (begin
(arguments (reader))
end)
else (begin
(parenthesized_expression (reader))
end))))
end

and arguments (reader : Kava_state.state) : Kava_state.state =
begin
let reader' = ((Kava_state.advance (reader))) in
let rec loop_1 reader' =
(if (((not ((Kava_state.is_punct (reader') (")"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) then (begin
let reader' = (match (Kava_reader_holds.held_word (reader')) with
| Kava_reader_holds.Own -> ((or_fault ((Kava_reader_holds.handover (reader')))))
| Kava_reader_holds.Lent -> ((lending (reader')))
| Kava_reader_holds.In_out -> ((or_fault ((Kava_reader_holds.lending_for_change (reader')))))
| Kava_reader_holds.Unheld when (Kava_state.is_punct (reader') ("...")) -> (begin
(or_fault ((expression ((Kava_reader_uses.spread_met (reader'))) (Kava_reader_syntax.At_element_end))))
end)
| Kava_reader_holds.Unheld -> ((or_fault ((expression (reader') (Kava_reader_syntax.At_element_end)))))) in
let reader' = (or_fault ((Kava_reader_syntax.skip_comma (reader') (")")))) in
(loop_1 (reader'))
end)
else ((or_fault ((Kava_state.expect_punct (reader') (")"))))))
in
loop_1 reader'
end

and lending (reader : Kava_state.state) : Kava_state.state =
begin
let keyword = (Kava_state.token (reader)) in
let first = (U64.plus ((reader : Kava_state.state).at) (1)) in
let place = (((reader : Kava_state.state).file) ^ ", line " ^ ((U64.to_str ((keyword : Kava_tokens.spanned).line)))) in
let first_start = ((Kava_state.token_at (reader) (first)) : Kava_tokens.spanned).start in
let src = (reader : Kava_state.state).src in
let lent = (or_fault ((expression ((Kava_state.advance (reader))) (Kava_reader_syntax.At_element_end)))) in
(Kava_reader_holds.lent_marked (lent) ~keyword:(keyword) ~first:(first) ~place:(place) ~first_start:(first_start) ~src:(src))
end

and parenthesized_expression (reader : Kava_state.state) : Kava_state.state =
begin
let opened = (or_fault ((Kava_state.expect_punct (reader) ("(")))) in
let inside = (or_fault ((expression (opened) (Kava_reader_syntax.At_close)))) in
(or_fault ((Kava_state.expect_punct (inside) (")"))))
end

and template (reader : Kava_state.state) : Kava_state.state =
begin
let reader' = ref ((Kava_state.advance (reader))) in
let open_ = ref (true) in
while !open_ do
begin
reader' := (or_fault ((expression (!reader') (Kava_reader_syntax.At_close))));
(match ((Kava_state.token (!reader')) : Kava_tokens.spanned).kind with
| Lexer.Template_middle (_) -> (begin
reader' := (Kava_state.advance (!reader'));
()
end)
| Lexer.Template_tail (_) -> (begin
reader' := (Kava_state.advance (!reader'));
open_ := false;
()
end)
| _ -> (begin
(raise (Fault ((Kava_state.fault_here (!reader') ("a template's substitution that never closes")))))
end))
end
done;
!reader'
end

(* port-suspect 4 long-function: 71 lines (Roc line 1461) *)
and member (reader : Kava_state.state) ~invariants:(invariants) ~class_name:(class_name) : Kava_state.state =
begin
(if (Kava_state.is_punct (reader) (";")) then (begin
(Kava_state.advance (reader))
end)
else (let after_ghost = ((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind in
let is_ghost_member = ((not (Lexer.token_kind_is_eq (after_ghost) (Lexer.Punct ("(")))) && (not (Lexer.token_kind_is_eq (after_ghost) (Lexer.Punct ("="))))) in
(if (((Kava_state.is_word (reader) ("ghost"))) && ((((Kava_state.is_next_on_line (reader))) && (is_ghost_member)))) then (begin
(ghost_field (reader))
end)
else (let is_static = (((Kava_state.is_word (reader) ("static"))) && (not (Lexer.token_kind_is_eq (((Kava_state.next_token (reader)) : Kava_tokens.spanned).kind) (Lexer.Punct ("("))))) in
let keyed = (if is_static then (begin
(Kava_state.advance (reader))
end)
else (begin
reader
end)) in
let is_accessor = (((((Kava_state.is_word (keyed) ("get"))) || ((Kava_state.is_word (keyed) ("set"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.next_token (keyed)) : Kava_tokens.spanned).kind) (Lexer.Punct ("("))))) in
let key = (if is_accessor then (begin
(Kava_state.advance (keyed))
end)
else (begin
keyed
end)) in
let named = (if (Kava_state.is_punct (key) ("[")) then (begin
(array_literal (key))
end)
else (begin
(Kava_state.advance (key))
end)) in
(if (Kava_state.is_punct (named) ("(")) then (begin
let placing = (if is_static then (begin
Kava_reader_functions.Plain
end)
else ((if (Kava_state.is_word (key) ("constructor")) then (begin
Kava_reader_functions.Constructor
end)
else (begin
Kava_reader_functions.Method
end)))) in
(method_ (named) (({ contract_of = placing; kind = (if ((placing) = (Kava_reader_functions.Constructor)) then (Kava_state.Constructor)
else (Kava_state.Method)); invariants = invariants; name = ""; site = (key : Kava_state.state).at } : Kava_reader_functions.placing)))
end)
else ((if (((Kava_state.is_punct (named) (":"))) && ((((not (is_static))) && ((not (is_accessor)))))) then (begin
(declared_field (named) ~class_name:(class_name) ~name_index:((key : Kava_state.state).at))
end)
else (begin
let typed = (if (Kava_state.is_punct (named) (":")) then (begin
((or_fault ((Kava_reader_annotations.annotation (named) (false)))) : _ Kava_reader_syntax.parsed).reader
end)
else (begin
named
end)) in
let valued = (if (Kava_state.is_punct (typed) ("=")) then (begin
(or_fault ((expression ((Kava_state.advance (typed))) (Kava_reader_syntax.At_statement_end))))
end)
else (begin
typed
end)) in
(or_fault ((Kava_reader_syntax.statement_end (valued))))
end))))))))
end

(* port-suspect 4 long-function: 41 lines (Roc line 1541) *)
and declared_field (reader : Kava_state.state) ~class_name:(class_name) ~name_index:(name_index) : Kava_state.state =
begin
let name_token = (Kava_state.token_at (reader) (name_index)) in
let typed = (or_fault ((Kava_reader_annotations.annotation (reader) (true)))) in
let after_type = (typed : _ Kava_reader_syntax.parsed).reader in
let valued = (if (Kava_state.is_punct (after_type) ("=")) then (begin
(or_fault ((expression ((Kava_state.advance (after_type))) (Kava_reader_syntax.At_statement_end))))
end)
else (begin
after_type
end)) in

(* port-suspect 1 keyword-rename: initializer is an OCaml keyword (Roc line 1550) *)
let initializer_ = (if (Kava_state.is_punct (after_type) ("=")) then (begin
({ first = (U64.plus ((after_type : Kava_state.state).at) (1)); past = (valued : Kava_state.state).at } : Kava_state.stretch)
end)
else (begin
({ first = (valued : Kava_state.state).at; past = (valued : Kava_state.state).at } : Kava_state.stretch)
end)) in
let ended = (or_fault ((Kava_reader_syntax.statement_end (valued)))) in
let rest_start = ((Kava_state.token (after_type)) : Kava_tokens.spanned).start in
let rest_end = ((Kava_state.previous_token (ended)) : Kava_tokens.spanned).end_ in
let cuts = (Rlist.of_list [ ({ start = (name_token : Kava_tokens.spanned).start; end_ = (name_token : Kava_tokens.spanned).end_; text = "" } : Edits.edit); ({ start = rest_start; end_ = rest_end; text = "" } : Edits.edit) ]) in
let field = ({ class_name = class_name; index = name_index; shape = ((typed : _ Kava_reader_syntax.parsed).parsed : Kava_reader_annotations.annotation_result).shape; initializer_ = initializer_ } : Kava_state.state_typed_fields) in
({ (ended) with typed_fields = (Rlist.append ((ended : Kava_state.state).typed_fields) (field)); tree_cuts = (Rlist.concat ((ended : Kava_state.state).tree_cuts) (cuts)) } : Kava_state.state)
end

and ghost_field (reader : Kava_state.state) : Kava_state.state =
begin
let keyword = (Kava_state.token (reader)) in
let code = (reader : Kava_state.state).code in
let named = (Kava_state.advance ((Kava_state.with_code (reader) (Kava_state.Ghostly)))) in
let field = (or_fault ((match ((Kava_state.token (named)) : Kava_tokens.spanned).kind with
| Lexer.Name (word) -> (Ok (word))
| _ -> (Error ((Kava_state.fault_here (named) ("expected a ghost field's name"))))))) in
let past_name = (Kava_state.advance (({ (named) with ghost_fields = (Rlist.append ((named : Kava_state.state).ghost_fields) (field)) } : Kava_state.state))) in
let typed = (if (Kava_state.is_punct (past_name) (":")) then (begin
((or_fault ((Kava_reader_annotations.annotation (past_name) (false)))) : _ Kava_reader_syntax.parsed).reader
end)
else (begin
past_name
end)) in
let valued = (if (Kava_state.is_punct (typed) ("=")) then (begin
(or_fault ((expression ((Kava_state.advance (typed))) (Kava_reader_syntax.At_statement_end))))
end)
else (begin
typed
end)) in
let ended = (or_fault ((Kava_reader_syntax.statement_end (valued)))) in
(Kava_state.ghost_deleted ((Kava_state.with_code (ended) (code))) (keyword))
end

and declaration_statement (reader : Kava_state.state) (kind : declaration_statement_argument) : Kava_state.state =
begin
let declared = (declaration (reader) (kind)) in
let ended = (or_fault ((Kava_reader_syntax.statement_end ((declared : _ Kava_reader_syntax.parsed).reader)))) in
let checks = (Rlist.map ((declared : _ Kava_reader_syntax.parsed).parsed) ((fun typed ->
(Kava_checks.guard ((Kava_types.check_of ((typed : Kava_reader_annotations.declared).shape) ((typed : Kava_reader_annotations.declared).name))) (({ file = (ended : Kava_state.state).file; what = ("type " ^ ((typed : Kava_reader_annotations.declared).name) ^ ": " ^ ((typed : Kava_reader_annotations.declared).text)); line = (typed : Kava_reader_annotations.declared).line } : Kava_checks.failure)))))) in
(if (Rlist.is_empty (checks)) then (begin
ended
end)
else (begin
let line = (Rstr.join_with (checks) (" ")) in
let inserted = (match (Kava_reader_syntax.ended_at (ended)) with
| Kava_state.Semicolon (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 226) *)
at) -> ((Edits.insertion (at) ((" " ^ (line)))))
| Kava_state.No_semicolon (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 227) *)
at) -> ((Edits.insertion (at) (("; " ^ (line)))))) in
(Kava_state.with_edits (ended) (({ strip_edits = Rlist.empty; checked_edits = (Rlist.of_list [ inserted ]) } : Kava_state.with_edits_argument)))
end))
end

(* port-suspect 4 long-function: 56 lines (Roc line 238) *)
and declaration (reader : Kava_state.state) (kind : declaration_statement_argument) : Kava_reader_annotations.declared Rlist.t Kava_reader_syntax.parsed =
begin
let reader' = ref ((Kava_state.advance (reader))) in
let typed' = ref (Rlist.empty) in
let more = ref (true) in
while !more do
begin
let first = (Kava_state.token (!reader')) in
let first_index = (!reader' : Kava_state.state).at in
let name = (match (first : Kava_tokens.spanned).kind with
| Lexer.Name (word) -> (Kava_checks.Named (word))
| _ -> (Kava_checks.Patterned)) in
let uses_before = (Rlist.len ((!reader' : Kava_state.state).uses)) in
let bound = (binding (!reader')) in
reader' := (match kind with
| Const -> (begin
let is_bound = (fun met ->
(((met : Kava_state.use).role) = (Kava_state.Bound))) in
let bound_here = (Rlist.keep_if ((Rlist.drop_first ((bound : Kava_state.state).uses) (uses_before))) (is_bound)) in
let binding_at = (Rlist.map (bound_here) ((fun met ->
(met : Kava_state.use).index))) in
({ (bound) with constants = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 256) *)
(Rlist.concat ((bound : Kava_state.state).constants) (binding_at)) } : Kava_state.state)
end)
| Let -> (bound));
(if (Kava_state.is_punct (!reader') (":")) then (begin
let typed = (or_fault ((Kava_reader_annotations.annotation (!reader') (((name) <> (Kava_checks.Patterned)))))) in
reader' := (typed : _ Kava_reader_syntax.parsed).reader;
(match name with
| Kava_checks.Named (word) -> (begin
reader' := ({ (!reader') with typed_names = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 267) *)
(Rlist.append ((!reader' : Kava_state.state).typed_names) (({ index = first_index; shape = ((typed : _ Kava_reader_syntax.parsed).parsed : Kava_reader_annotations.annotation_result).shape; text = ((typed : _ Kava_reader_syntax.parsed).parsed : Kava_reader_annotations.annotation_result).text } : Kava_state.state_typed_names))) } : Kava_state.state);
typed' := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 273) *)
(Rlist.append (!typed') (({ name = word; shape = ((typed : _ Kava_reader_syntax.parsed).parsed : Kava_reader_annotations.annotation_result).shape; text = ((typed : _ Kava_reader_syntax.parsed).parsed : Kava_reader_annotations.annotation_result).text; line = (first : Kava_tokens.spanned).line } : Kava_reader_annotations.declared)));
()
end)
| Kava_checks.Patterned -> (()))
end));
(if (Kava_state.is_punct (!reader') ("=")) then (begin
reader' := (or_fault ((expression ((Kava_state.advance (!reader'))) (Kava_reader_syntax.At_declarator_end))));
()
end));
(if (Kava_state.is_punct (!reader') (",")) then (begin
reader' := (Kava_state.advance (!reader'));
()
end)
else (begin
more := false;
()
end))
end
done;
({ reader = !reader'; parsed = !typed' } : _ Kava_reader_syntax.parsed)
end

and do_while (reader : Kava_state.state) : Kava_state.state =
begin
let line = ((Kava_state.token (reader)) : Kava_tokens.spanned).line in

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 1324) *)
let at = (reader : Kava_state.state).at in
let code = (reader : Kava_state.state).code in
let body = (or_fault ((statement ((Kava_state.advance (reader)))))) in
(if (not ((Kava_state.is_word (body) ("while")))) then (begin
(raise (Fault ((Kava_state.fault_here (body) ("expected `while` after a `do` loop's body")))))
end)
else (let body_past = (body : Kava_state.state).at in
let tested = (parenthesized_expression ((Kava_state.advance (body)))) in
let ended = (if (Kava_state.is_punct (tested) (";")) then (begin
(Kava_state.advance (tested))
end)
else (begin
tested
end)) in
let do_body = ({ line = line; first = (U64.plus (at) (1)); past = body_past } : Kava_state.loop_body) in
let past = (ended : Kava_state.state).at in
let looped = (Kava_state.with_loop_body (ended) (({ code = code; body = do_body } : Kava_state.with_loop_body_argument))) in
({ (looped) with loops = (Rlist.append ((looped : Kava_state.state).loops) (({ first = at; past = past } : Kava_state.stretch))) } : Kava_state.state)))
end

and ghost_statement (reader : Kava_state.state) : Kava_state.state =
begin
let keyword = (Kava_state.token (reader)) in
let code = (reader : Kava_state.state).code in
let inside = (Kava_state.with_code ((Kava_state.advance (reader))) (Kava_state.Ghostly)) in
let uses_before = (Rlist.len ((inside : Kava_state.state).uses)) in
let declared = (if (Kava_state.is_word (inside) ("let")) then (begin
Some (Let)
end)
else ((if (Kava_state.is_word (inside) ("const")) then (begin
Some (Const)
end)
else (begin
None
end)))) in
let named = (match declared with
| Some (kind) -> (begin
let ended = (declaration_statement (inside) (kind)) in
let bound = (Kava_reader_uses.bound_names (ended) (uses_before)) in
({ (ended) with ghost_names = (Rlist.concat ((ended : Kava_state.state).ghost_names) (bound)) } : Kava_state.state)
end)
| None -> ((or_fault ((statement (inside)))))) in
(Kava_state.ghost_deleted ((Kava_state.with_code (named) (code))) (keyword))
end

and loop_head (reader : Kava_state.state) : Kava_state.state =
begin
let opened = (or_fault ((Kava_state.expect_punct (reader) ("(")))) in
let started = (if (Kava_state.is_word (opened) ("let")) then (begin
((declaration (opened) (Let)) : _ Kava_reader_syntax.parsed).reader
end)
else ((if (Kava_state.is_word (opened) ("const")) then (begin
((declaration (opened) (Const)) : _ Kava_reader_syntax.parsed).reader
end)
else ((if (Kava_state.is_punct (opened) (";")) then (begin
opened
end)
else (begin
(or_fault ((expression (opened) (Kava_reader_syntax.At_close))))
end)))))) in
(if (((Kava_state.is_word (started) ("of"))) || ((Kava_state.is_word (started) ("in")))) then (begin
(or_fault ((Kava_state.expect_punct ((or_fault ((expression ((Kava_state.advance (started))) (Kava_reader_syntax.At_close))))) (")"))))
end)
else ((if (Kava_state.is_punct (started) (")")) then (begin
(Kava_state.advance (started))
end)
else (begin
let tested_from = (or_fault ((Kava_state.expect_punct (started) (";")))) in
let tested = (or_fault ((expression (tested_from) (Kava_reader_syntax.At_close)))) in
let updated_from = (or_fault ((Kava_state.expect_punct (tested) (";")))) in
let updated = (or_fault ((expression (updated_from) (Kava_reader_syntax.At_close)))) in
(or_fault ((Kava_state.expect_punct (updated) (")"))))
end))))
end

(* port-suspect 4 long-function: 63 lines (Roc line 1245) *)
and loop_rest (reader : Kava_state.state) (first : int) : Kava_state.state =
begin
let reader' = ref (reader) in
let invariants = ref (Rlist.empty) in
let reading = ref (true) in
while !reading do
begin
let on_line = (Kava_state.is_next_on_line (!reader')) in
let next_kind = ((Kava_state.next_token (!reader')) : Kava_tokens.spanned).kind in
(if (((Kava_state.is_word (!reader') ("invariant"))) && (((on_line) && ((Kava_reader_syntax.is_clause_start (next_kind)))))) then (begin
let read = (clause (!reader') (Kava_reader_syntax.At_clause_end)) in
reader' := (Kava_state.deleted_in_both ((read : _ Kava_reader_syntax.parsed).reader) (({ first = (!reader' : Kava_state.state).at; past = ((read : _ Kava_reader_syntax.parsed).reader : Kava_state.state).at } : Kava_state.stretch)));
invariants := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1261) *)
(Rlist.append (!invariants) (((read : _ Kava_reader_syntax.parsed).parsed : clause_result).clause));
()
end)
else ((if (Kava_reader_claims.is_cost_start (!reader')) then (begin
let read = (cost_clause (!reader')) in
let kept = (match ((read : _ Kava_reader_syntax.parsed).parsed : Kava_state.claim).over with
| Kava_state.Over { class_ = 
(* port-suspect 1 keyword-rename: class is an OCaml keyword (Roc line 1267) *)
class_; _ } when (Kava_reader_claims.is_drafted (class_)) -> (begin
(Rlist.drop_last (((read : _ Kava_reader_syntax.parsed).reader : Kava_state.state).drafted) (1))
end)
| _ -> (((read : _ Kava_reader_syntax.parsed).reader : Kava_state.state).drafted)) in
reader' := ({ ((read : _ Kava_reader_syntax.parsed).reader) with loop_claims = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1274) *)
(Rlist.append (((read : _ Kava_reader_syntax.parsed).reader : Kava_state.state).loop_claims) (((read : _ Kava_reader_syntax.parsed).parsed : Kava_state.claim).line)); drafted = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 1275) *)
(Rlist.append (kept) (({ what = "a loop's `cost`"; index = (!reader' : Kava_state.state).at } : Kava_state.state_drafted))) } : Kava_state.state);
()
end)
else (begin
reading := false;
()
end))))
end
done;
(if (not ((Rlist.is_empty (!invariants)))) then (begin
(if (not ((Kava_state.is_punct (!reader') ("{")))) then (begin
(raise (Fault ((Kava_state.fault_here (!reader') ("a loop with an invariant takes a block as its body")))))
end));
let checks = (invariant_guards (!invariants) ((!reader' : Kava_state.state).file)) in
let checked = (Edits.insertion (((Kava_state.token (!reader')) : Kava_tokens.spanned).end_) ((" " ^ ((Rstr.join_with (checks) (" ")))))) in
reader' := (Kava_state.with_edits (!reader') (({ strip_edits = Rlist.empty; checked_edits = (Rlist.of_list [ checked ]) } : Kava_state.with_edits_argument)));
()
end));
let looped = (or_fault ((statement (!reader')))) in
let body = ({ line = ((Kava_state.token_at (looped) (first)) : Kava_tokens.spanned).line; first = (!reader' : Kava_state.state).at; past = (looped : Kava_state.state).at } : Kava_state.loop_body) in
({ ((Kava_state.with_loop_body (looped) (({ code = (!reader' : Kava_state.state).code; body = body } : Kava_state.with_loop_body_argument)))) with loops = (Rlist.append ((looped : Kava_state.state).loops) (({ first = first; past = (looped : Kava_state.state).at } : Kava_state.stretch))) } : Kava_state.state)
end

and return_statement (reader : Kava_state.state) : Kava_state.state =
begin
let keyword = (Kava_state.token (reader)) in
(if (((reader : Kava_state.state).code) <> (Kava_state.Ordinary)) then (begin
(raise (Fault ((Kava_state.fault_here (reader) ("a ghost or a clause can't return")))))
end)
else ((if (Rlist.is_empty ((reader : Kava_state.state).frames)) then (begin
(raise (Fault ((Kava_state.fault_here (reader) ("a `return` outside a function")))))
end)
else (let past = (Kava_state.advance (reader)) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 1185) *)
let after = (Kava_state.token (past)) in
let is_bare = (((Kava_state.is_punct (past) (";"))) || ((((Kava_state.is_closer ((after : Kava_tokens.spanned).kind))) || ((Equality.break_is_eq ((after : Kava_tokens.spanned).before) (Lexer.New_line)))))) in
let valued = (if is_bare then (begin
past
end)
else (begin
(or_fault ((expression (past) (Kava_reader_syntax.At_statement_end))))
end)) in
let ended = (or_fault ((Kava_reader_syntax.statement_end (valued)))) in
let site = ({ keyword_start = (keyword : Kava_tokens.spanned).start; keyword_end = (keyword : Kava_tokens.spanned).end_; returned = (if is_bare then (begin
Kava_state.Bare
end)
else (begin
Kava_state.Valued
end)); ending = (Kava_reader_syntax.ended_at (ended)); next_token = (ended : Kava_state.state).at } : Kava_state.return_site) in
let frames = (let evaluated_1 = (Rlist.drop_last ((ended : Kava_state.state).frames) (1)) in
let evaluated_2 = (Rlist.append (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 1207) *)
(match (Rlist.last ((ended : Kava_state.state).frames)) with Ok value -> value | Error _ -> Rlist.empty)) (site)) in
(Rlist.append (evaluated_1) (evaluated_2))) in
({ (ended) with frames = frames } : Kava_state.state)))))
end

(* port-suspect 4 long-function: 44 lines (Roc line 1642) *)
and size_generator (reader : Kava_state.state) : Kava_state.state =
begin
let keyword = (Kava_state.token (reader)) in
let named = (Kava_state.next_token (reader)) in
let name = (Kava_state.one_line (reader) ((let evaluated_1 = (U64.plus ((reader : Kava_state.state).at) (1)) in
let evaluated_2 = (U64.plus ((reader : Kava_state.state).at) (2)) in
({ first = evaluated_1; past = evaluated_2 } : Kava_state.stretch)))) in
(if (((((reader : Kava_state.state).code) <> (Kava_state.Ordinary))) || ((not ((Rlist.is_empty ((reader : Kava_state.state).frames)))))) then (begin
(raise (Fault ((Kava_state.fault_here (reader) ("a `size` generator stands at the top level")))))
end)
else ((if (Rlist.contains ~eq:Rstr.is_eq ((reader : Kava_state.state).sizes) (name)) then (begin
(raise (Fault ((Kava_state.fault_here (reader) (("a second `size` generator for `" ^ (name) ^ "`"))))))
end)
else (let kept = (Rlist.len ((reader : Kava_state.state).strip_edits)) in
let renamed = ({ start = (keyword : Kava_tokens.spanned).start; end_ = (named : Kava_tokens.spanned).end_; text = ("function $kava_size_" ^ (name)) } : Edits.edit) in
let at_parameters = (Kava_state.with_edits (({ (reader) with at = (U64.plus ((reader : Kava_state.state).at) (2)) } : Kava_state.state)) (({ strip_edits = Rlist.empty; checked_edits = (Rlist.of_list [ renamed ]) } : Kava_state.with_edits_argument))) in
let read = (method_ (at_parameters) (({ contract_of = Kava_reader_functions.Plain; kind = Kava_state.Function; invariants = Rlist.empty; name = ""; site = (reader : Kava_state.state).at } : Kava_reader_functions.placing))) in
let whole = (Edits.deletion ((reader : Kava_state.state).src) (({ start = (keyword : Kava_tokens.spanned).start; end_ = ((Kava_state.previous_token (read)) : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut))) in
({ (read) with strip_edits = (Rlist.append ((Rlist.take_first ((read : Kava_state.state).strip_edits) (kept))) (whole)); sizes = (Rlist.append ((read : Kava_state.state).sizes) (name)) } : Kava_state.state)))))
end

and switch_statement (reader : Kava_state.state) : Kava_state.state =
begin
let tested = (parenthesized_expression ((Kava_state.advance (reader)))) in
let reader' = ((or_fault ((Kava_state.expect_punct (tested) ("{"))))) in
let rec loop_1 reader' =
(if (((not ((Kava_state.is_punct (reader') ("}"))))) && (not (Lexer.token_kind_is_eq (((Kava_state.token (reader')) : Kava_tokens.spanned).kind) (Lexer.End)))) then (begin
let reader' = (if (Kava_state.is_word (reader') ("case")) then (begin
let labelled = (or_fault ((expression ((Kava_state.advance (reader'))) (Kava_reader_syntax.At_colon)))) in
(or_fault ((Kava_state.expect_punct (labelled) (":"))))
end)
else ((if (((Kava_state.is_word (reader') ("default"))) && ((Lexer.token_kind_is_eq (((Kava_state.next_token (reader')) : Kava_tokens.spanned).kind) (Lexer.Punct (":"))))) then (begin
(Kava_state.advance ((Kava_state.advance (reader'))))
end)
else (begin
(or_fault ((statement (reader'))))
end)))) in
(loop_1 (reader'))
end)
else ((or_fault ((Kava_state.expect_punct (reader') ("}"))))))
in
loop_1 reader'
end

and try_statement (reader : Kava_state.state) : Kava_state.state =
begin
let tried = (block ((Kava_state.advance (reader)))) in
let caught = (if (Kava_state.is_word (tried) ("catch")) then (begin
let past = (Kava_state.advance (tried)) in
let bound = (if (Kava_state.is_punct (past) ("(")) then (begin
let named = (binding ((Kava_state.advance (past)))) in
(or_fault ((Kava_state.expect_punct (named) (")"))))
end)
else (begin
past
end)) in
(block (bound))
end)
else (begin
tried
end)) in
(if (Kava_state.is_word (caught) ("finally")) then (begin
(block ((Kava_state.advance (caught))))
end)
else (begin
caught
end))
end
