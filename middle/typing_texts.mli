(* The one home of typing's message text: why a value fits no typed place,
   the words for each reason a type isn't known, and the fix each refusal
   offers; written when a refusal is made, and only then. Each text is the
   Roc's, byte for byte. Roc oracle: KavaTypingReasons
   (kava/roc/KavaTypingReasons.roc), and KavaTypingSyntax's texts
   (power_allowed, comparator_name, verb_of, compound_text). The walk's own
   refusal texts join this module as U5-2 ports them. *)

(* What a subject names: "" for none, a name, or an expression spelled. *)
val subject_text : Known.subject -> string

(* A value a local is given, as a reason names it: a type's written name,
   `an integer literal`, `nothing`, `a value with no known type`. *)
val described_text : Known.described -> string

(* A value as a reason names it: KavaTypingReasons.description. *)
val known_text : Known.known -> string

(* An unknown value's reason, as a message says it after the value. *)
val reason : Known.unknowing -> string

(* A value held to a typed place: its text, whether it is a division, the
   place's words (`` `x` ``, `the i64[]'s item`) and the place's type. The
   caller writes [text] and [place] only once the value doesn't fit. *)
type fitting = { text : string; is_division : bool; place : string; shape : Kava_types.shape }

(* The refusal of a value that doesn't fit its typed place, or None when it
   fits (KavaTypingReasons.fit_why). *)
val fit_refusal : Known.known -> fitting -> string option

(* The fix of a value that doesn't fit its typed place
   (KavaTypingReasons.fix_for). *)
val fix : Known.known -> fitting -> string

(* Why a pattern may not write a local held to its type, and the fixes. *)
val pattern_write_refusal : string -> Kava_types.shape -> string

(* A function as a message names it: `` `f` ``, `the comparator`, `the function`. *)
val function_name_text : Known.function_name -> string

(* A join's operator as written. *)
val join_operator_text : Known.join_operator -> string

(* An untyped place, as a refusal says it. *)
val untyped_place_text : Known.untyped_place -> string

(* Why a function value has no type yet, and the fixes the Roc's walk
   names: a closure's, a passed function's, a builtin's answer's root. *)
val function_type_missing : string
val closure_fix : string
val passed_function_fix : string
val typed_root_fix : string -> string

(* Why a number reaches an integer's place only by a named rounding. *)
val fraction_why : string

(* What a refused `**` says it takes (KavaTypingSyntax.power_allowed). *)
val power_allowed : string

(* The refusal of a program that declares one of kava's conversions' names
   (KavaTyping.found_in's first check). *)
val reserved_name_refusal : string -> string

(* The refusal of a `**` in a program the type rules don't judge, which
   holds no integer (KavaTyping.found_in's second check). *)
val unjudged_power_refusal : string

(* A comparator's name in a message (KavaTypingSyntax.comparator_name). *)
val comparator_name : string

(* An operator's verb, `adds`, `compares`, `combines` (KavaTypingSyntax.verb_of). *)
val operator_verb : Ast.binary_operator -> string

(* A compound assignment's operator, `+=` (KavaTypingSyntax.compound_text). *)
val compound_text : Ast.binary_operator -> string

(* A method's signature as a refusal writes it, `` `get(x: i32): number` ``,
   or `untyped` for none (KavaTypingClasses.signature_text). *)
val signature_text : string -> Typing_shapes.function_types option -> string

(* What the class checks refuse (KavaTypingClasses): a type naming `void`,
   a TypeScript-only name or no class of the program; a declared field with
   no value, a whole value spelled `2.0`, or no literal of its type ([written]
   is the value as the program writes it); a member that doesn't keep its
   parent's types. *)
type class_refusal =
  | Void_named
  | Typescript_named of string
  | Class_missing of string
  | Field_valueless of { owner : string; field_name : string; shape : Kava_types.shape }
  | Field_misspelled of { written : string; value : float; is_negated : bool; shape : Kava_types.shape }
  | Field_unliteral of { owner : string; field_name : string; shape : Kava_types.shape; written : string }
  | Field_redeclared of { class_name : string; member_name : string; own : Kava_types.shape; inherited : Kava_types.shape }
  | Field_over_method of { class_name : string; member_name : string }
  | Method_over_field of { class_name : string; member_name : string }
  | Method_retyped of { class_name : string; member_name : string; own : Typing_shapes.function_types option; inherited : Typing_shapes.function_types option }

(* A class check's refusal text, `type: ` first. *)
val class_refusal_text : class_refusal -> string
