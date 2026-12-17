(* What typing knows of an expression, and why it knows nothing: the facts
   the walk carries, with no rendered text inside. Roc oracle:
   KavaTypingTypes' Known, Unknowing, Described, JoinFix, UntypedPlace and
   Want (kava/roc/KavaTypingTypes.roc:14-275).

   The Roc writes an expression's text into the fact when it is made
   (`Unknown({ subject : Str, .. })`, the Str payloads of Unknowing and
   UntypedPlace): every member read, call and item read pays for a text
   that only a refusal reads, and a chain `a.b.c...` pays quadratically.
   Here a fact holds the node, or a name, and Typing_texts writes the text
   when a refusal is made, and only then (the U4/U5 design's section 3, row
   5). A name stays a string: it is the program's identifier, not a text. *)

(* What a reason says is unknown: nothing named (the Roc's ""), a name as
   written (a local's, a callee's, `null`), or an expression, spelled as
   Expression_text spells it. *)
type subject = Unnamed | Named of string | Written of Ast.expression

(* A value a local is given, as a reason names it (KavaTypingTypes.Described). *)
type described = Described_shape of Kava_types.shape | Described_literal | Described_unassigned | Described_untyped

(* The kind of collection made with no declared type. *)
type made = Made_map | Made_set | Made_array

(* Why a value's type isn't known: a tag with its data, as the Roc's
   Unknowing, each renamed to say what it is. Typing_texts.reason writes
   its words and Typing_texts.fix its fix, from the tag alone. *)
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
  | Integer_literals_alone  (* an array written of integer literals alone *)
  | Untyped_object_literal
  | Builtin
  | Declared_nowhere
  | Read_early
  | Untyped_parameter
  | Starts_as_literal
  | Declared_valueless  (* the Roc's DeclaredNoValue *)
  | Sides_differ
  | Loose_arithmetic
  | Mixes_types
  | Own_bitwise
  | Own_arithmetic
  | Builtin_arithmetic of string option  (* the local the builtin was called on, when it is one *)
  | Own_number_conversion
  | Typeless  (* the Roc's NoKnownType *)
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
  | Math_on_i64 of string  (* the `Math` method called on an i64 *)
  | Loop_head_item
  | Loop_head_rows  (* a part of a row written in a loop's head and taken apart there *)
  | Unknown_item
  | Entry_taken_apart  (* a typed Map's entry, in a loop's head, taken apart past `[key, value]` *)
  | Given_both of described * described  (* the two values a local is given *)
  | Made_untyped of made
  | Item_of_untyped_array of Ast.expression  (* the array an item is read of, at its root *)
  | Field_of_untyped_item of Ast.expression  (* a field of such an item: the array, at its root *)
  | Index_not_integer of Ast.expression * Kava_types.shape  (* the key, and its type *)
  | Index_unknown of Ast.expression  (* the key *)
  | Map_iterator of Kava_types.shape * Ast.expression  (* the Map's type, and the iterator *)
  | Call_void of { callee : string; is_said : bool }  (* the callee's name; whether its `: void` is written, or its body returns no value *)
  | Call_untyped of string
  | Named_untyped of string  (* a callee of no function type, by its name *)
  | Untyped_callee
  | Unanswered of string  (* the Roc's NoKnownAnswer: the global or the method called *)
  | Unlisted_method of string
  | Closure_made of string  (* a call of the function named, which returns a closure *)
  | Closure_used of { holder : subject; maker : string }  (* a closure used: what holds it, and its maker *)
  | Parameter_called of string  (* a call of the untyped parameter named *)
  | Unknown_receiver of Ast.expression  (* a string's method called on this, of no known type *)

(* What an expression is known as: a declared type, a type the walk
   inferred, an integer literal waiting for a type from its context,
   nothing (a local declared with no value), or unknown, with why. *)
type known =
  | Declared of Kava_types.shape
  | Plain of Kava_types.shape
  | Literal
  | Unassigned
  | Unknown of { subject : subject; why : unknowing }

(* The fix a refused join names, by what its other side is
   (KavaTypingTypes.JoinFix). *)
type join_fix =
  | Other_type of Kava_types.shape  (* a value of another type, kept apart *)
  | Type_the_name of string  (* a local with no type, typed where it is declared *)
  | Type_the_parameter of string
  | Type_the_place  (* a literal, which takes the type of the place it goes to *)
  | Type_the_source  (* any other value with no type, annotated where it comes from *)

(* A function as a message names it: by its name, or as the comparator,
   or, with no name, as the function (KavaTypingFunctions.roc:106-112). *)
type function_name = Named_function of string | Comparator | Anonymous

(* The operator that joins two values: `&&`, `||`, `??`, `?:`. *)
type join_operator = And_join | Or_join | Nullish_join | Conditional_join

(* An untyped place a typed array or record reaches
   (KavaTypingTypes.UntypedPlace; KavaTypingLocals.kept_typed). *)
type untyped_place =
  | Function_result of function_name  (* the Roc's ResultOf *)
  | Enclosing_array  (* ArrayLiteral: the array it goes in *)
  | Enclosing_object  (* ObjectLiteral *)
  | Property_target of Ast.target  (* PropertyOf: the property written *)
  | Item_target of Ast.target  (* ItemOf: the item written *)
  | Untyped_method of string  (* MethodOf: the method called *)
  | Local_method of string * string  (* MethodOfLocal: the method, and the local of no type it is called on *)
  | Untyped_code of string  (* the untyped function called *)
  | Untyped_destination  (* GivenToUntyped: what it is given to is untyped code *)
  | Untyped_parameter_place of string * string  (* ParameterOf: the function and its untyped parameter *)
  | Untyped_parameters of string  (* ParametersOf: the function *)
  | Parameter_missing of string  (* NoParameterThere: the function *)
  | Thrown  (* a thrown value, which an untyped `catch` receives *)
  | Accumulated  (* `reduce`'s initial value, its untyped accumulator *)
  | Free_name of string  (* a name the program declares where Resolve places nothing *)
  | Function_value of string  (* a function value called by the name that holds it *)
  | Joined of { other : Ast.expression; operator : join_operator; fix : join_fix }
      (* JoinedWith: the other side of `&&`, `||`, `??` or `?:`, and the operator *)

(* What a place wants of a value walked into it: a type known before the
   walk, or none (C7). *)
type want = Want of Kava_types.shape | Free

(* An unknown value: KavaTypingShapes.unknown. *)
val unknown : subject -> unknowing -> known

(* A value as a reason names it: KavaTypingReasons.description_of. *)
val described : known -> described
