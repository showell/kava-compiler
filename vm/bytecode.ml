open Roc

type kind = Mutable | Fixed | Self_name

type update = { delta : float; at : Source_position.t }

type op_update_boxed = 
{ slot : int; name : Rstr.t; kind : kind; step : update }

type op_make_closure = 
{ code : int; captures : int Rlist.t; definition : Ast.js_function_definition }

type op_check_destructurable = 
{ properties : Ast.js_property_pattern list; origin : Value_rules.origin; 
at : Source_position.t }

type assigned = { slot : int; name : Rstr.t; kind : kind; 
at : Source_position.t }

type call_site = { count : int; callee : Ast.js_expression; 
at : Source_position.t }

type handling = Catching | Finishing

type named = { slot : int; name : Rstr.t; 
at : Source_position.t }

type rounding = Truncated | Floored

type op = Push_number of float | Push_text of Rstr.t | Push_boolean of bool | Push_null | Push_undefined | Pop | Duplicate | Duplicate_pair | Nip | Swap | Rotate | Load_local of int | Store_local of int | Set_local of int | Load_boxed of named | Peek_boxed of int | Store_boxed of assigned | Set_boxed of int | New_box of int | Copy_box of int | Load_builtin of int | Missing_name of { name : Rstr.t; at : Source_position.t } | Throw_unready of { name : Rstr.t; at : Source_position.t } | Throw_constant of Source_position.t | Refuse of Rstr.t | Append_local of { slot : int; at : Source_position.t } | Update_local of { slot : int; step : update } | Update_boxed of op_update_boxed | Update_fixed of Source_position.t | Update_property of { key : Rstr.t; step : update } | Update_index of update | Unary of Operators.unary_operator * Source_position.t | Binary of Operators.binary_operator * Source_position.t | Template_part of Rstr.t * Source_position.t | Jump of int | Loop of int | Jump_if_false of int | Skip_if_falsy of int | Skip_if_truthy of int | Skip_if_defined of int | Skip_if_not_undefined of int | Jump_if_same of int | Short_if_nullish of int | Make_array of { count : int; at : Source_position.t } | New_array | Append_item | Append_spread of { source : Ast.js_expression; at : Source_position.t } | New_object | New_instance of Rstr.t Rlist.t | Instance_of of Rstr.t | Set_field of Rstr.t | Spread_fields of Source_position.t | Get_property of Rstr.t * Source_position.t | Get_index of Source_position.t | Set_property of Rstr.t * Source_position.t | Set_index of Source_position.t | Make_closure of op_make_closure | Call of call_site | Call_spread of { callee : Ast.js_expression; at : Source_position.t } | Method_lookup of Rstr.t * Source_position.t | Call_method of { name : Rstr.t; site : call_site } | Call_method_spread of { name : Rstr.t; callee : Ast.js_expression; at : Source_position.t } | Call_indexed of call_site | Construct of { count : int; callee : Ast.js_expression; at : Source_position.t } | Array_of_length of Source_position.t | Iter_start of { source : Ast.js_expression; at : Source_position.t } | Iter_next of { slot : int; exit : int } | Destructure_items of { origin : Value_rules.origin; at : Source_position.t } | Item_of of int | Items_from of int | Check_destructurable of op_check_destructurable | Properties_left of { keys : Rstr.t Rlist.t; at : Source_position.t } | Enter_try of { handler : int; kind : handling } | Leave_try | Rethrow | Return | Throw of Source_position.t | Rounded of rounding * Source_position.t | Program_arguments | Finish

type entry = Fresh_box of int | Filled_box of int | Captured_box of { slot : int; capture : int }

type declaration = { slot : int; 
at : Source_position.t }

type arguments = Each of int | Packed of int

type code = { ops : op array; frame_size : int; arguments : arguments; entry : entry array; form : Ast.form; declarations : declaration Rlist.t }

type program_frame_declared = 
Slot of int | Boxed of int

type program_frame = 
program_frame_declared option

type program = { codes : code array; main : int; frame : program_frame }
