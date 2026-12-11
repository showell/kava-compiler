(* Generated from kava/roc/KavaState.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type code = Ordinary | Ghostly | Clausal

type role = Read | Assigned | Updated | Bound | Field | Field_written | Shorthand | Handed

type use = { name : Rstr.t; index : int; line : int; column : int; role : role; code : code }

type stretch = { first : int; past : int }

type return_site_ending = 
(* port-suspect 2 anonymous-union-type: named for the union in ReturnSite's field ending (Roc line 63) *)
Semicolon of int | No_semicolon of int

type return_site_returned = 
(* port-suspect 2 anonymous-union-type: named for the union in ReturnSite's field returned (Roc line 62) *)
Valued | Bare

type return_site = { keyword_start : int; keyword_end : int; returned : return_site_returned; ending : return_site_ending; next_token : int }

type charged_site_kind = 
(* port-suspect 2 anonymous-union-type: named for the union in ChargedSite's field kind (Roc line 238) *)
Called of Rstr.t | Spread | Grown of Rstr.t | Grown_by of Rstr.t

type charged_site = { index : int; kind : charged_site_kind }

type proved_clause_word = 
(* port-suspect 2 anonymous-union-type: named for the union in ProvedClause's field word (Roc line 320) *)
Requires | Ensures

type proved_clause = { word : proved_clause_word; text : Rstr.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 322) *)
at : int }

type contracted_parameters = 
(* port-suspect 2 anonymous-record-type: named for the record each item of Contracted's field parameters is (Roc line 331) *)
{ name : Rstr.t; shape : Kava_checks.parameter_shape }

type contracted = { site : int; name : Rstr.t; parameters : contracted_parameters Rlist.t; clauses : proved_clause Rlist.t }

type contracts = Proved | Guarded

type sized_class = Logarithmic | Linear | Linearithmic | Quadratic | Cubic

type claim_over = 
(* port-suspect 2 anonymous-union-type: named for the union in Claim's field over (Roc line 271) *)
Constant | Over of { class_ : sized_class; size : Kava_cost_size.claim_size }

type claim = { over : claim_over; token : int; line : int; column : int }

type function_kind = Function | Method | Constructor | Arrow

type costed_body = 
(* port-suspect 2 anonymous-union-type: named for the union in Costed's field body (Roc line 290) *)
Framed of { open_ : int; close : int } | Unframed

type costed = { name : Rstr.t; claim : claim; body : costed_body; kind : function_kind; parameters : Kava_checks.parameter Rlist.t; result_said : bool; bound_to : Rstr.t }

type edge_guarded = { name : Rstr.t; guards : Kava_checks.edge_guard Rlist.t }

type expect_span = { start : int; end_ : int; first : Lexer.source_position; past : Lexer.source_position }

type expected = { keyword : int; past : int; span : expect_span }

type loop_body = { line : int; first : int; past : int }

type parameter_holds_holds = 
(* port-suspect 2 anonymous-record-type: named for the record each item of ParameterHolds's field holds is (Roc line 224) *)
{ name : Rstr.t; hold : Kava_checks.parameter_hold }

type parameter_holds = { site : int; holds : parameter_holds_holds Rlist.t }

type typed_body = { first : int; past : int; typed : bool }

type typed_function_parameters = 
(* port-suspect 2 anonymous-record-type: named for the record each item of TypedFunction's field parameters is (Roc line 209) *)
{ name : Rstr.t; shape : Kava_checks.parameter_shape; rest : bool }

type typed_function_result = 
(* port-suspect 2 anonymous-union-type: named for the union in TypedFunction's field result (Roc line 215) *)
Typed of Kava_types.shape * Rstr.t | Void | Untyped

type typed_function = { site : int; parameters : typed_function_parameters Rlist.t; result : typed_function_result }

type state_argument_holds = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field argument_holds is (Roc line 134) *)
{ index : int; hold : Kava_checks.parameter_hold }

type state_body_wraps = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field body_wraps is (Roc line 80) *)
{ opened : Edits.edit; ended : Edits.edit }

type state_carried = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field carried is (Roc line 98) *)
{ text : Rstr.t; line : int }

type state_drafted = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field drafted is (Roc line 139) *)
{ what : Rstr.t; index : int }

type state_functions = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field functions is (Roc line 112) *)
{ name : Rstr.t; first : int; past : int }

type state_owned_declared = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field owned_declared is (Roc line 132) *)
{ index : int; fixed : bool }

type state_typed_fields = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field typed_fields is (Roc line 164) *)
{ class_name : Rstr.t; index : int; shape : Kava_types.shape; initializer_ : stretch }

type state_typed_names = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field typed_names is (Roc line 148) *)
{ index : int; shape : Kava_types.shape; text : Rstr.t }

type state_typed_parameters = 
(* port-suspect 2 anonymous-record-type: named for the record each item of State's field typed_parameters is (Roc line 157) *)
{ index : int; shape : Kava_types.shape }

type state = { src : int Rlist.t; tokens : Kava_tokens.spanned Rlist.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 70) *)
at : int; file : Rstr.t; code : code; strip_edits : Edits.edit Rlist.t; checked_edits : Edits.edit Rlist.t; body_wraps : state_body_wraps Rlist.t; uses : use Rlist.t; results_named : use Rlist.t; constants : int Rlist.t; ghost_names : Rstr.t Rlist.t; ghost_fields : Rstr.t Rlist.t; loops : stretch Rlist.t; bodies : stretch Rlist.t; frames : return_site Rlist.t Rlist.t; olds : int; carried : state_carried Rlist.t; loop_bodies : loop_body Rlist.t; sites : charged_site Rlist.t; cost_claims : costed Rlist.t; loop_claims : int Rlist.t; sizes : Rstr.t Rlist.t; functions : state_functions Rlist.t; bodies_typed : typed_body Rlist.t; edge_guards : edge_guarded Rlist.t; owned_declared : state_owned_declared Rlist.t; parameter_holds : parameter_holds Rlist.t; argument_holds : state_argument_holds Rlist.t; drafted : state_drafted Rlist.t; contracts : contracts; contracted_functions : contracted Rlist.t; typed_names : state_typed_names Rlist.t; signatures : typed_function Rlist.t; typed_parameters : state_typed_parameters Rlist.t; typed_fields : state_typed_fields Rlist.t; tree_cuts : Edits.edit Rlist.t; aliases : Kava_types.alias Rlist.t; alias_starts : int Rlist.t; expects : expected Rlist.t }

type source = { src : int Rlist.t; tokens : Kava_tokens.spanned Rlist.t; file : Rstr.t; contracts : contracts }

type with_edits_argument = 
(* port-suspect 2 anonymous-record-type: named for the record with_edits takes as argument (Roc line 520) *)
{ strip_edits : Edits.edit Rlist.t; checked_edits : Edits.edit Rlist.t }

type with_use_argument = 
(* port-suspect 2 anonymous-record-type: named for the record with_use takes as argument (Roc line 578) *)
{ index : int; name : Rstr.t; role : role }

type with_loop_body_argument = 
(* port-suspect 2 anonymous-record-type: named for the record with_loop_body takes as argument (Roc line 634) *)
{ code : code; body : loop_body }

(* port-suspect 4 long-function: 42 lines (Roc line 336) *)
let start_of (source : source) : state =
({ src = (source : source).src; tokens = (source : source).tokens; at = 0; file = (source : source).file; code = Ordinary; strip_edits = Rlist.empty; checked_edits = Rlist.empty; body_wraps = Rlist.empty; uses = Rlist.empty; results_named = Rlist.empty; constants = Rlist.empty; ghost_names = Rlist.empty; ghost_fields = Rlist.empty; loops = Rlist.empty; bodies = Rlist.empty; frames = Rlist.empty; olds = 0; carried = Rlist.empty; loop_bodies = Rlist.empty; sites = Rlist.empty; cost_claims = Rlist.empty; loop_claims = Rlist.empty; sizes = Rlist.empty; functions = Rlist.empty; bodies_typed = Rlist.empty; edge_guards = Rlist.empty; owned_declared = Rlist.empty; parameter_holds = Rlist.empty; argument_holds = Rlist.empty; drafted = Rlist.empty; contracts = (source : source).contracts; contracted_functions = Rlist.empty; typed_names = Rlist.empty; signatures = Rlist.empty; typed_parameters = Rlist.empty; typed_fields = Rlist.empty; tree_cuts = Rlist.empty; aliases = Rlist.empty; alias_starts = Rlist.empty; expects = Rlist.empty } : state)

let token_at (reader : state) (index : int) : Kava_tokens.spanned =
(match (Rlist.get ((reader : state).tokens) (index)) with
| Ok (found) -> (found)
| Error (Out_of_bounds) -> (begin
let why = "KavaState.token_at: the tokens end with an end token" in

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 386) *)
(match (Rlist.last ((reader : state).tokens)) with Ok value -> value | Error _ -> (Crash.crash why))
end))

let token (reader : state) : Kava_tokens.spanned =
(token_at (reader) ((reader : state).at))

let next_token (reader : state) : Kava_tokens.spanned =
(token_at (reader) ((U64.plus ((reader : state).at) (1))))

let previous_token (reader : state) : Kava_tokens.spanned =
(token_at (reader) ((U64.minus_saturated ((reader : state).at) (1))))

let advance (reader : state) : state =
(if (Lexer.token_kind_is_eq (((token (reader)) : Kava_tokens.spanned).kind) (Lexer.End)) then (begin
reader
end)
else (begin
({ (reader) with at = (U64.plus ((reader : state).at) (1)) } : state)
end))

let is_punct (reader : state) (text : Rstr.t) : bool =
(Lexer.token_kind_is_eq (((token (reader)) : Kava_tokens.spanned).kind) (Lexer.Punct (text)))

let is_word (reader : state) (text : Rstr.t) : bool =
(Lexer.token_kind_is_eq (((token (reader)) : Kava_tokens.spanned).kind) (Lexer.Name (text)))

let is_closer (kind : Lexer.token_kind) : bool =
(match kind with
| Lexer.Punct (")") -> (true)
| Lexer.Punct ("]") -> (true)
| Lexer.Punct ("}") -> (true)
| Lexer.End -> (true)
| Lexer.Template_middle (_) -> (true)
| Lexer.Template_tail (_) -> (true)
| _ -> (false))

let is_next_on_line (reader : state) : bool =
begin
let next = (next_token (reader)) in
(((Equality.break_is_eq ((next : Kava_tokens.spanned).before) (Lexer.Same_line))) && (not (Lexer.token_kind_is_eq ((next : Kava_tokens.spanned).kind) (Lexer.End))))
end

let fault_here (reader : state) (why : Rstr.t) : Lexer.fault =
begin
let current = (token (reader)) in
({ why = why; position = ({ line = (current : Kava_tokens.spanned).line; column = (current : Kava_tokens.spanned).column } : Lexer.source_position) } : Lexer.fault)
end

let one_line (reader : state) (stretch : stretch) : Rstr.t =
begin
let first = (stretch : stretch).first in
let past = (stretch : stretch).past in
let out = ref (Rlist.empty) in
let at = (first) in
let rec loop_1 at =
(if (U64.is_lt (at) (past)) then (begin
let here = (token_at (reader) (at)) in
(if (((U64.is_gt (at) (first))) && ((U64.is_gt ((here : Kava_tokens.spanned).start) (((token_at (reader) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 501) *)
(U64.minus (at) (1)))) : Kava_tokens.spanned).end_)))) then (begin
out := (Rlist.append (!out) (32 (* ' ' *)));
()
end));
out := (Rlist.concat (!out) ((Rlist.sublist ((reader : state).src) ~start:((here : Kava_tokens.spanned).start) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 506) *)
(U64.minus ((here : Kava_tokens.spanned).end_) ((here : Kava_tokens.spanned).start))))));
let at = (U64.plus (at) (1)) in
(loop_1 (at))
end)
else (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 510) *)
(match (Rstr.from_utf8 (!out)) with Ok value -> value | Error _ -> (Crash.crash "KavaState.one_line: tokens hold whole characters"))))
in
loop_1 at
end

let spelling (reader : state) (index : int) : Rstr.t =
(match ((token_at (reader) (index)) : Kava_tokens.spanned).kind with
| Lexer.End -> ("the end of the program")
| _ -> (("`" ^ ((one_line (reader) (({ first = index; past = (U64.plus (index) (1)) } : stretch)))) ^ "`")))

let expect_punct (reader : state) (text : Rstr.t) : (state, Lexer.fault) result =
(if (is_punct (reader) (text)) then (begin
Ok ((advance (reader)))
end)
else (begin
Error ((fault_here (reader) (("expected `" ^ (text) ^ "`, found " ^ ((spelling (reader) ((reader : state).at)))))))
end))

let past_closing (reader : state) (index : int) : int =
begin
let depth = (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 465) *)
0) in
let at = (index) in
let done_ = ref (false) in
let rec loop_1 at depth =
(if (not (!done_)) then (begin
let kind = ((token_at (reader) (at)) : Kava_tokens.spanned).kind in
let depth = (match kind with
| Lexer.Punct ("(") -> ((I64.plus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 471) *)
1)))
| Lexer.Punct ("[") -> ((I64.plus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 472) *)
1)))
| Lexer.Punct ("{") -> ((I64.plus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 473) *)
1)))
| Lexer.Template_head (_) -> ((I64.plus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 474) *)
1)))
| Lexer.Punct (")") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 475) *)
(I64.minus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 475) *)
1)))
| Lexer.Punct ("]") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 476) *)
(I64.minus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 476) *)
1)))
| Lexer.Punct ("}") -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 477) *)
(I64.minus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 477) *)
1)))
| Lexer.Template_tail (_) -> (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits (Roc line 478) *)
(I64.minus (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 478) *)
1)))
| _ -> (depth)) in
let at = (U64.plus (at) (1)) in
(if (((I64.is_eq (depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 482) *)
0))) || ((Lexer.token_kind_is_eq (kind) (Lexer.End)))) then (begin
done_ := true;
()
end));
(loop_1 (at) (depth))
end)
else (at))
in
loop_1 at depth
end

let with_edits (reader : state) (edits : with_edits_argument) : state =
(match (reader : state).code with
| Ordinary -> (({ (reader) with strip_edits = (Rlist.concat ((reader : state).strip_edits) ((edits : with_edits_argument).strip_edits)); checked_edits = (Rlist.concat ((reader : state).checked_edits) ((edits : with_edits_argument).checked_edits)) } : state))
| Ghostly -> (({ (reader) with checked_edits = (Rlist.concat ((reader : state).checked_edits) ((edits : with_edits_argument).checked_edits)) } : state))
| Clausal -> (reader))

let deleted_in_both (reader : state) (stretch : stretch) : state =
begin
let start = ((token_at (reader) ((stretch : stretch).first)) : Kava_tokens.spanned).start in

(* port-suspect 1 keyword-rename: end is an OCaml keyword (Roc line 542) *)
let end_ = ((token_at (reader) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 542) *)
(U64.minus ((stretch : stretch).past) (1)))) : Kava_tokens.spanned).end_ in
let cut = (Edits.deletion ((reader : state).src) (({ start = start; end_ = end_; side = Edits.Spaces_before } : Edits.cut))) in
(with_edits (reader) (({ strip_edits = (Rlist.of_list [ cut ]); checked_edits = (Rlist.of_list [ cut ]) } : with_edits_argument)))
end

let expect_statements (reader : state) : Edits.edit Rlist.t =
(Rlist.map ((reader).expects) ((fun expected ->
(Edits.deletion ((reader : state).src) (({ start = ((expected).span).start; end_ = ((expected).span).end_; side = Edits.Spaces_after } : Edits.cut))))))

let with_use (reader : state) (meeting : with_use_argument) : state =
begin
let here = (token_at (reader) ((meeting : with_use_argument).index)) in
let met = ({ name = (meeting : with_use_argument).name; index = (meeting : with_use_argument).index; line = (here : Kava_tokens.spanned).line; column = (here : Kava_tokens.spanned).column; role = (meeting : with_use_argument).role; code = (reader : state).code } : use) in
(if (Rstr.is_eq ((met : use).name) ("result")) then (begin
({ (reader) with uses = (Rlist.append ((reader).uses) (met)); results_named = (Rlist.append ((reader).results_named) (met)) } : state)
end)
else (begin
({ (reader) with uses = (Rlist.append ((reader).uses) (met)) } : state)
end))
end

let with_code (reader : state) (code : code) : state =
({ (reader) with code = code } : state)

let ghost_deleted (reader : state) (keyword : Kava_tokens.spanned) : state =
begin
let whole = (Edits.deletion ((reader : state).src) (({ start = (keyword : Kava_tokens.spanned).start; end_ = ((previous_token (reader)) : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut))) in
let word = (Edits.deletion ((reader : state).src) (({ start = (keyword : Kava_tokens.spanned).start; end_ = (keyword : Kava_tokens.spanned).end_; side = Edits.Spaces_after } : Edits.cut))) in
(with_edits (reader) (({ strip_edits = (Rlist.of_list [ whole ]); checked_edits = (Rlist.of_list [ word ]) } : with_edits_argument)))
end

let with_loop_body (reader : state) (read : with_loop_body_argument) : state =
(match (read : with_loop_body_argument).code with
| Ordinary -> (({ (reader) with loop_bodies = (Rlist.append ((reader).loop_bodies) ((read : with_loop_body_argument).body)) } : state))
| _ -> (reader))
