(* What typing knows of an expression. Roc oracle: KavaTypingTypes. *)

type subject = Unnamed | Named of string | Written of Ast.expression

type described = Described_shape of Kava_types.shape | Described_literal | Described_unassigned | Described_untyped

type made = Made_map | Made_set | Made_array

type unknowing =
  | Fits_no_type
  | Optional_chain
  | Is_class
  | Is_function
  | Is_instance
  | Unproved_instance
  | Array_holes  (* `new Array(n)` not filled: its items are holes *)
  | Destructuring
  | Given_by_pattern
  | Bound_by_pattern
  | Taken_apart
  | Caught
  | Class_part
  | Spread
  | Refused
  | Untyped_property
  | Untyped_array_literal
  | Integer_literals_alone
  | Untyped_object_literal
  | Builtin
  | Declared_nowhere
  | Read_early
  | Untyped_parameter
  | Starts_as_literal
  | Declared_valueless
  | Sides_differ
  | Loose_arithmetic
  | Mixes_types
  | Own_bitwise
  | Own_arithmetic
  | Builtin_arithmetic of string option
  | Own_number_conversion
  | Typeless
  | Property_written
  | Item_written
  | Constructor_call
  | Builtin_answer
  | May_be_undefined
  | Is_undefined
  | New_untyped_array
  | Callback_answer
  | Math_on_non_number
  | Math_on_spread
  | Math_mixed_i64
  | Math_on_i64 of string
  | Loop_head_item
  | Loop_head_rows
  | Unknown_item
  | Entry_taken_apart
  | Given_both of described * described
  | Made_untyped of made
  | Item_of_untyped_array of Ast.expression
  | Field_of_untyped_item of Ast.expression
  | Index_not_integer of Ast.expression * Kava_types.shape
  | Index_unknown of Ast.expression
  | Map_iterator of Kava_types.shape * Ast.expression
  | Call_void of { callee : string; is_said : bool }
  | Call_untyped of string
  | Named_untyped of string
  | Untyped_callee
  | Unanswered of string
  | Unlisted_method of string
  | Closure_made of string
  | Closure_used of { holder : subject; maker : string }
  | Parameter_called of string
  | Unknown_receiver of Ast.expression

type known = Declared of Kava_types.shape | Plain of Kava_types.shape | Literal | Unassigned | Unknown of { subject : subject; why : unknowing }

type join_fix = Other_type of Kava_types.shape | Type_the_name of string | Type_the_parameter of string | Type_the_place | Type_the_source

type function_name = Named_function of string | Comparator | Anonymous

type join_operator = And_join | Or_join | Nullish_join | Conditional_join

type untyped_place =
  | Function_result of function_name
  | Enclosing_array
  | Enclosing_object
  | Property_target of Ast.target
  | Item_target of Ast.target
  | Untyped_method of string
  | Local_method of string * string
  | Untyped_code of string
  | Untyped_destination
  | Untyped_parameter_place of string * string
  | Untyped_parameters of string
  | Parameter_missing of string
  | Thrown
  | Accumulated
  | Free_name of string
  | Function_value of string
  | Joined of { other : Ast.expression; operator : join_operator; fix : join_fix }

type want = Want of Kava_types.shape | Free

let unknown subject why = Unknown { subject; why }

let described = function
  | Declared shape | Plain shape -> Described_shape shape
  | Literal -> Described_literal
  | Unassigned -> Described_unassigned
  | Unknown _ -> Described_untyped
