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

(* A comparator's name in a message (KavaTypingSyntax.comparator_name). *)
val comparator_name : string

(* An operator's verb, `adds`, `compares`, `combines` (KavaTypingSyntax.verb_of). *)
val operator_verb : Ast.binary_operator -> string

(* A compound assignment's operator, `+=` (KavaTypingSyntax.compound_text). *)
val compound_text : Ast.binary_operator -> string
