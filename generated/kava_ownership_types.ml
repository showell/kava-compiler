(* Generated from kava/roc/KavaOwnershipTypes.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type typing = Typed of Kava_types.shape | Untyped

type held = Kava_state.parameter_hold

type parameter_typing = { name : Rstr.t; shape : typing }

type facts_arguments = 
(* port-suspect 2 anonymous-record-type: named for the record each item of Facts's field arguments is (Roc line 48) *)
{ line : int; column : int; hold : Kava_checks.parameter_hold }

type facts_owned = 
(* port-suspect 2 anonymous-record-type: named for the record each item of Facts's field owned is (Roc line 32) *)
{ line : int; column : int; fixed : bool; shape : typing }

type facts_parameters = 
(* port-suspect 2 anonymous-record-type: named for the record each item of Facts's field parameters is (Roc line 40) *)
{ line : int; column : int; holds : held Rlist.t; shapes : parameter_typing Rlist.t }

type facts = { owned : facts_owned Rlist.t; parameters : facts_parameters Rlist.t; arguments : facts_arguments Rlist.t }

type append_form = 
(* port-suspect 2 anonymous-union-type: named for the union in Append's field form (Roc line 61) *)
Plus | Plus_assign

type append = { name : Lexer.source_position; operator : Lexer.source_position; form : append_form }

type variable = { scope : int; index : int }

type container = { name : Rstr.t; variable : variable }

type mode = Plain | Owned | Owned_const | In_out | Lent_parameter | Part of container

type status = Live | Spent of int | Maybe_spent of int

type tracked = { variable : variable; name : Rstr.t; mode : mode; status : status; owner : int; shape : typing }

type path = tracked Rlist.t

type callee = { variable : variable; name : Rstr.t; holds : held Rlist.t }

type gathered = { serial : int; moves : Lexer.source_position Rlist.t; appends : append Rlist.t; captured : variable Rlist.t; callees : (variable, callee) Rdict.t; matched : Lexer.source_position Rlist.t; spent : tracked Rlist.t; takes : Lexer.source_position Rlist.t; take_calls : Lexer.source_position Rlist.t }

type walk = { facts : facts; scopes : int Rlist.t; function_ : int; declaring : bool }

type flow = { path : path; gathered : gathered; walk : walk }

type jump_kind = 
(* port-suspect 2 anonymous-union-type: named for the union in Jump's field kind (Roc line 141) *)
Breaks | Continues

type jump = { kind : jump_kind; label : Roc_shaped_ast.label; path : path }

type out_falls = 
(* port-suspect 2 anonymous-union-type: named for the union in Out's field falls (Roc line 149) *)
path option

type out = { falls : out_falls; jumps : jump Rlist.t; gathered : gathered }

type pass = { leaving_paths : path Rlist.t; back_paths : path Rlist.t; out : out }

type handling = Kept | Lent | Moved | Handed | Lent_for_change | Test

type items_callback = { numbers : int Rlist.t; container : container; shape : typing }

type items = Items of items_callback | No_items

type reached = { root : tracked; shape : typing }

type reach = Item | Field of Rstr.t | Got of Rstr.t

let append_is_eq (a : append) (b : append) =
Equality.token_place_is_eq a.name b.name
&& Equality.token_place_is_eq a.operator b.operator
&& ( = ) a.form b.form

let is_place (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 184) *)
at : Lexer.source_position) (place : Lexer.source_position) : bool =
(((U64.is_eq ((at : Lexer.source_position).line) ((place : Lexer.source_position).line))) && ((U64.is_eq ((at : Lexer.source_position).column) ((place : Lexer.source_position).column))))

let place_of (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 187) *)
at : Lexer.source_position) : Lexer.source_position =
at
