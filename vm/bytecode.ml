(* Cut over from the transpiler's output for js/roc/Bytecode.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

type kind = Mutable | Fixed | Self_name

type update = { delta : float; fixity : Ast.fixity; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 369) *)
at : Lexer.source_position }

type op_update_boxed = 
(* port-suspect 2 anonymous-record-type: named for the record Op's UpdateBoxed holds (Roc line 73) *)
{ slot : int; name : Rstr.t; kind : kind; step : update }

type op_make_closure = 
(* port-suspect 2 anonymous-record-type: named for the record Op's MakeClosure holds (Roc line 121) *)
{ code : int; captures : int Rlist.t; definition : Ast.function_definition }

type op_check_destructurable = 
(* port-suspect 2 anonymous-record-type: named for the record Op's CheckDestructurable holds (Roc line 161) *)
{ properties : Ast.property_pattern list; origin : Value_rules.origin; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 161) *)
at : Lexer.source_position }

type assigned = { slot : int; name : Rstr.t; kind : kind; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 360) *)
at : Lexer.source_position }

(* A call's [callee] as written, shared with the tree, not copied: its text
   (Value_rules.source_text) is made only where a dump or a message prints
   it, so compiling a long chain of calls stays linear. *)
type call_site = { count : int; callee : Ast.expression; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 373) *)
at : Lexer.source_position }

type handling = Catching | Finishing

type named = { slot : int; name : Rstr.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 358) *)
at : Lexer.source_position }

type op = Push_number of float | Push_text of Rstr.t | Push_boolean of bool | Push_null | Push_undefined | Pop | Duplicate | Duplicate_pair | Nip | Swap | Rotate | Load_local of int | Store_local of int | Set_local of int | Load_boxed of named | Peek_boxed of int | Store_boxed of assigned | Set_boxed of int | New_box of int | Copy_box of int | Load_builtin of int | Missing_name of { name : Rstr.t; at : Lexer.source_position } | Throw_unready of { name : Rstr.t; at : Lexer.source_position } | Throw_constant of Lexer.source_position | Refuse of Rstr.t | Append_local of { slot : int; at : Lexer.source_position } | Update_local of { slot : int; step : update } | Update_boxed of op_update_boxed | Update_fixed of Lexer.source_position | Update_property of { key : Rstr.t; step : update } | Update_index of update | Unary of Ast.unary_operator * Lexer.source_position | Binary of Ast.binary_operator * Lexer.source_position | Template_part of Rstr.t * Lexer.source_position | Jump of int | Loop of int | Jump_if_false of int | Skip_if_falsy of int | Skip_if_truthy of int | Skip_if_defined of int | Skip_if_not_undefined of int | Jump_if_same of int | Short_if_nullish of int | Make_array of { count : int; at : Lexer.source_position } | New_array | Append_item | Append_spread of { source : Ast.expression; at : Lexer.source_position } | New_object | New_instance of Rstr.t Rlist.t | Instance_of of Rstr.t | Set_field of Rstr.t | Spread_fields of Lexer.source_position | Get_property of Rstr.t * Lexer.source_position | Get_index of Lexer.source_position | Set_property of Rstr.t * Lexer.source_position | Set_index of Lexer.source_position | Make_closure of op_make_closure | Call of call_site | Call_spread of { callee : Ast.expression; at : Lexer.source_position } | Method_lookup of Rstr.t * Lexer.source_position | Call_method of { name : Rstr.t; site : call_site } | Call_method_spread of { name : Rstr.t; callee : Ast.expression; at : Lexer.source_position } | Call_indexed of call_site | Construct of { count : int; callee : Ast.expression; at : Lexer.source_position } | Array_of_length of Lexer.source_position | Iter_start of { source : Ast.expression; at : Lexer.source_position } | Iter_next of { slot : int; exit : int } | Destructure_items of { origin : Value_rules.origin; at : Lexer.source_position } | Item_of of int | Items_from of int | Check_destructurable of op_check_destructurable | Properties_left of { keys : Rstr.t Rlist.t; at : Lexer.source_position } | Enter_try of { handler : int; kind : handling } | Leave_try | Rethrow | Return | Throw of Lexer.source_position | Finish

type entry = Fresh_box of int | Filled_box of int | Captured_box of { slot : int; capture : int }

type declaration = { slot : int; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 384) *)
at : Lexer.source_position }

type arguments = Each of int | Packed of int

(* A code's ops and entry and a program's codes are arrays, written once
   by Compile and never after: the VM reads an op per step, and a call
   its entry, by index. *)
type code = { ops : op array; frame_size : int; arguments : arguments; entry : entry array; form : Ast.form; declarations : declaration Rlist.t }

type program_frame_declared = 
(* port-suspect 2 anonymous-union-type: named for the union in Declared's payload (Roc line 411) *)
Slot of int | Boxed of int

type program_frame = 
(* port-suspect 2 anonymous-union-type: named for the union in Program's field frame (Roc line 411) *)
program_frame_declared option

type program = { codes : code array; main : int; frame : program_frame }

