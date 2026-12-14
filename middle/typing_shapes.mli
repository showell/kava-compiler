(* Typing's facts of a type and a number: each type's name as a message
   writes it, where two number types meet, which types an integer literal
   fits, whether a value fits a typed place, and the types the builtins
   answer. Roc oracle: KavaTypingShapes (kava/roc/KavaTypingShapes.roc),
   with KavaTypingReasons.is_fit, which is no text.

   Two types are one by Kava_types.equal. Where the Roc tests a type against
   a scalar (`scalar == Number`), this tests the constructor: the same
   answer for every type a program can write (see is_numeric's note).

   KavaTypingShapes.scalar_of is not ported: every type is proved there
   (each leaf answers Typed), so it is the identity. *)

(* Kava's own conversions and searches, which a program may call and never
   declare (KavaTypingShapes.reserved), in the Roc's order. *)
val reserved_names : string list

(* A type's name in a message: `number`, `i64[]`, `Map<string, i32>`, a
   record as `{ b: i32, a: string }`, its fields in written order. This is
   not Kava_types.spelling, whose record fields are sorted. *)
val written_name : Kava_types.shape -> string

(* A type's name after its article: `an i32`, `an i64[]`, `a number`. *)
val articled_name : Kava_types.shape -> string

(* Whether a value of the type can be changed in place: an array, a
   record, an instance, a Map or a Set. *)
val is_changeable : Kava_types.shape -> bool

(* Whether a type is `number`, `i32` or `i64`; whether it is `i32` or
   `i64`. By constructor: the Roc compares spellings, so a class a program
   names `number` would be numeric there (a finding, not ported). *)
val is_numeric : Kava_types.shape -> bool
val is_integer : Kava_types.shape -> bool

(* The type an array's items come to, arrays inside arrays unwrapped. *)
val innermost : Kava_types.shape -> Kava_types.shape

(* Whether two types are one type that never changes in place. *)
val is_same_scalar : Kava_types.shape -> Kava_types.shape -> bool

(* The one number type two number types meet at, where the narrower
   converts to the wider exactly; None where they meet nowhere (an i64 and
   a number, or anything not a number). *)
val meeting_type : Kava_types.shape -> Kava_types.shape -> Kava_types.shape option

(* Whether a default is a literal of a scalar type: a number of a number
   type's (a whole one in an integer's range), a string or a boolean. *)
val is_literal_default : Ast.expression -> Kava_types.shape -> bool

(* Whether an array's item may be read by index: a scalar, or a record
   whose fields are all scalars. *)
val is_read_by_index : Kava_types.shape -> bool

(* Whether a number literal is an integer literal: spelled as one (never
   `2.0`, `2.` or `2e0`) and a safe integer. The one home of the rule. *)
val is_integer_literal : float -> Lexer.spelling -> bool

(* Whether a literal's value is -0. *)
val is_negative_zero : float -> bool

(* Whether a whole literal's value is one of a number type's: any for
   `number` and `i64`, i32's range for `i32`, none for any other type. *)
val is_literal_value : float -> Kava_types.shape -> bool

(* Whether a value fits a typed place: its own type's, or a place its type
   widens to exactly. An inferred type fits only a type that never changes
   in place. (KavaTypingReasons.is_fit.) *)
val is_fit : Known.known -> Kava_types.shape -> bool

(* How a value's type was had: written where it was declared, or inferred
   by the walk. *)
type provenance = Declared_type | Inferred_type

(* An operand's type, when it has one (KavaTypingShapes.shape_of). *)
type operand = Typed_operand of Kava_types.shape * provenance | Literal_operand | Untyped_operand

val operand : Known.known -> operand

(* The evidence a coercion judges a value by (KavaTypingShapes.coerced_value). *)
val evidence : Known.known -> Coercions.evidence

(* The answer's type of a string's builtin method with a known answer, by
   the method's name; None for any other. *)
val text_method_answer : string -> Kava_types.shape option

(* A parameter's types as typing reads them: its name, its type when
   written, and whether it is a rest, `...xs: T[]`. *)
type parameter_types = { name : string; shape : Kava_types.shape option; is_rest : bool }

type result_type = Typed_result of Kava_types.shape | Void_result | Untyped_result

(* A function's types: its name, its parameters in order, its result
   (KavaTypingTypes.FunctionTypes). *)
type function_types = { name : string option; parameters : parameter_types list; result : result_type }

(* The parameter each of [count] arguments fills, in order: its own, or,
   from a rest parameter's place on, the rest, whose type there is its
   item's; None past the last parameter. One walk of the parameters. *)
val filled_parameters : function_types -> int -> parameter_types option list

(* Whether two signatures take and give the same types, their parameters'
   names aside and a rest marked; two absent signatures are the same
   (KavaTypingClasses.signature_types compared). *)
val is_same_signature : function_types option -> function_types option -> bool
