val conversions : string list

val reserved_names : string list

val written_name : Kava_types.shape -> string

val articled_name : Kava_types.shape -> string

val is_changeable : Kava_types.shape -> bool

val is_numeric : Kava_types.shape -> bool
val is_integer : Kava_types.shape -> bool

val innermost : Kava_types.shape -> Kava_types.shape

val is_same_scalar : Kava_types.shape -> Kava_types.shape -> bool

val meeting_type : Kava_types.shape -> Kava_types.shape -> Kava_types.shape option
val numeric_meeting : Kava_types.shape -> Kava_types.shape -> Kava_types.shape option
val is_exact_widening : Kava_types.shape -> Kava_types.shape -> bool

val is_literal_default : Ast.expression -> Kava_types.shape -> bool

val is_read_by_index : Kava_types.shape -> bool

val is_integer_literal : float -> Lexer.spelling -> bool

val is_negative_zero : float -> bool

val is_literal_value : float -> Kava_types.shape -> bool

val is_fit : Known.known -> Kava_types.shape -> bool

type provenance = Declared_type | Inferred_type

type operand = Typed_operand of Kava_types.shape * provenance | Literal_operand | Untyped_operand

val operand : Known.known -> operand

val evidence : Known.known -> Coercions.evidence

val text_method_answer : string -> Kava_types.shape option

type parameter_types = { name : string; shape : Kava_types.shape option; is_rest : bool }

type result_type = Typed_result of Kava_types.shape | Void_result | Untyped_result

type function_types = { name : string option; parameters : parameter_types list; result : result_type }

val filled_parameters : function_types -> int -> parameter_types option list

val is_same_signature : function_types option -> function_types option -> bool
