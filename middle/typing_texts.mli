(* The one home of typing's message text: why a value fits no typed place,
   the words for each reason a type isn't known, and the fix each refusal
   offers; written when a refusal is made, and only then. Each text is the
   Roc's, byte for byte. Roc oracle: KavaTypingReasons
   (kava/roc/KavaTypingReasons.roc), and KavaTypingSyntax's texts
   (power_allowed, comparator_name, verb_of, compound_text). The walk's own
   refusal texts join this module as U5-2 ports them. *)

(* Why an i64 meets a number only through `toNumber` (Steve, 12-17), the
   words every i64-to-number refusal gives; checks/beyond_roc.ml puts them
   in place of the Roc's older words in the Roc-held oracles. *)
val i64_to_number_why : string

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
   place's words (`` `x` ``, `the i64[]'s item`), the place's type, and
   whether the place is a Map's key or a Set's item, whose type is a string
   or an integer only, so its fix never retypes it otherwise. The caller
   writes [text] and [place] only once the value doesn't fit. *)
type fitting = { text : string; is_division : bool; place : string; shape : Kava_types.shape; is_key_place : bool }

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

(* The walk's refusals (KavaTypingExpressions, Declarations, Statements,
   Functions, Reads, Locals), each the Roc's text byte for byte, without
   its `type: ` (Typing_state adds it) unless it is a whole fault's. *)
val decimal_literal_refusal : Kava_types.shape -> float -> string
val negative_zero_refusal : Kava_types.shape -> string
val i32_literal_range_refusal : float -> string
val global_read_refusal : string -> string
val read_early_refusal : string -> Lexer.source_position -> string
val function_value_refusal : string -> string
val literal_given_refusal : Typing_state.literal_given -> string
val written_value_refusal : written:string -> value:string -> local:string -> string -> string
val own_local_refusal : text:string -> what:string -> local:string -> typed:string -> declared:Lexer.source_position option -> string
val inferred_array_text : string
val kept_in_local_refusal : local:string -> untyped:string -> Kava_types.shape -> string
val kept_typed_refusal : text:string -> Kava_types.shape -> Known.untyped_place -> string
val array_length_refusal : text:string -> string -> string
val array_holes_refusal : Kava_types.shape -> string
val map_source_refusal : text:string -> Kava_types.shape -> string
val map_pair_refusal : text:string -> Kava_types.shape -> string
val set_source_refusal : text:string -> item:Kava_types.shape -> found:Kava_types.shape option -> string
val rest_array_refusal : text:string -> array:Kava_types.shape -> place:string -> Kava_types.shape -> string
(* R1 (ITEM_LOANS.md, B): a bare item read of an array whose items can
   change; [is_bare_loan] when it is passed to a `lent` parameter. *)
val shared_item_refusal : text:string -> is_bare_loan:bool -> Kava_types.shape -> string
val field_missing_refusal : object_text:string -> Kava_types.shape -> string -> string
val method_value_refusal : text:string -> string -> string
val field_called_refusal : text:string -> key:string -> string -> string
val method_missing_refusal : text:string -> key:string -> string -> string
val field_undeclared_refusal : text:string -> key:string -> string -> string
val extra_field_refusal : key:string -> Kava_types.shape -> string
val later_spread_refusal : string
val lacking_field_refusal : field_name:string -> Kava_types.shape -> string
val misspelled_operand_refusal : text:string -> Kava_types.shape -> float -> string
val power_assignment_refusal : string
val power_range_refusal : literal:string -> Kava_integers.integer_type -> string
val power_refusal : string -> string
val mixed_refusal : text:string -> operator:Ast.binary_operator -> narrow:string -> Kava_types.shape -> Kava_types.shape -> string
val typeof_answer_refusal : text:string -> operator:Ast.binary_operator -> missed:string -> string
val bitwise_refusal : text:string -> Kava_types.shape -> string
val scalar_operands_refusal : text:string -> operator:Ast.binary_operator -> Kava_types.shape -> string
val integer_division_refusal : text:string -> left:string -> right:string -> Kava_types.shape -> string
val bit_not_refusal : operand:Ast.expression -> Kava_types.shape -> string
val typed_function_assigned_refusal : string -> string
val step_refusal : text:string -> local:string -> Kava_types.shape -> string
val typed_member_reach_refusal : text:string -> object_text:string -> string -> string
(* One array given to two parameters of one call. *)
val shared_arguments_refusal : function_name:string -> first:string -> second:string -> first_text:string -> second_text:string -> string

val spread_parameters_refusal : string -> string
(* A call with more arguments than its function declares parameters (no
   rest), at the first one past them (the x23 review's F1). *)
val extra_argument_refusal : function_name:string -> parameters:int -> arguments:int -> string
val missing_argument_refusal : function_name:string -> parameter:string -> Kava_types.shape -> string
val spread_place_refusal : Kava_types.shape -> string
val rest_type_refusal : parameter:string -> Kava_types.shape -> string
val named_function_expression_refusal : string -> string
val function_taken_refusal : string
val reaches_end_refusal : Known.function_name -> Kava_types.shape -> string
val valueless_refusal : string -> Kava_types.shape -> string
val throw_refusal : string
val try_refusal : string
val comparator_answer_refusal : string -> string
val void_return_refusal : Known.function_name -> string

(* A void call's value used as a value (anywhere but a statement of its
   own, a loop's update, or a result passed on by a function with no result
   type), naming the function: one whose `: void` is written, or one with no
   result type whose body returns no value. *)
val void_value_refusal : callee:string -> is_said:bool -> string

(* A function's result as a place: `` `f`'s result ``, `the function's result`. *)
val result_place : Known.function_name -> string
val expect_refusal : text:string -> Known.known -> string
val unmet_expect_refusal : string

(* The conversions' refusals (KavaTypingExpressions.conversion_type). *)
val wrap_i64_refusal : string
val two_values_refusal : string -> string
val integer_quotient_refusal : text:string -> Known.known -> string
val one_value_refusal : string -> string
val conversion_value_refusal : said:string -> string -> string
val numberless_text : string -> string
val wrap_value_refusal : string -> string

(* A typed array's methods' refusals (array_method, comparator_placed,
   callbacks_held). *)
val items_handed_refusal : text:string -> Kava_types.shape -> string
val comparator_unseen_refusal : text:string -> Kava_types.shape -> string
val concat_scalar_refusal : text:string -> argument:string -> string
val unknown_array_method_refusal : string -> Kava_types.shape -> string
val comparator_parameters_refusal : string
val array_slot_refusal : parameter:string option -> Kava_types.shape -> string
val rest_slot_refusal : Kava_types.shape -> string
val callback_placed_refusal : string -> Kava_types.shape -> string

(* A property's or an item's write refused (member_written, item_written,
   typed_change). *)
val typed_member_write_refusal : written:string -> object_text:string -> string -> string
val array_property_refusal : key:string -> Kava_types.shape -> string
val stepped_field_refusal : written:string -> Kava_types.shape -> string
val store_index_refusal : written:string -> key:string -> string
val item_changed_refusal : written:string -> Kava_types.shape -> string

(* A step as written, `++i` or `i++`, its target spelled. *)
val stepped_text : Ast.step -> Ast.fixity -> string -> string

(* A typed Map's or Set's method the rules don't know, and the ones they do. *)
val unknown_collection_method_refusal : text:string -> method_name:string -> owner:Kava_types.shape -> known:string -> string
val map_methods_known : string
val set_methods_known : string

(* Patterns' and record updates' refusals (take_apart, pattern_place_held,
   record_updated). *)
val changeable_parts_refusal : Kava_types.shape -> string
val method_taken_refusal : key:string -> string -> string
val pattern_place_refusal : written:string -> target:Ast.target -> Kava_types.shape -> string
val shared_field_refusal : text:string -> field_name:string -> string
val other_record_refusal : text:string -> Kava_types.shape -> Kava_types.shape -> string
val record_spread_refusal : string -> string
val unrecorded_text : text:string -> Kava_types.shape -> string

(* Tagged unions' refusals (LANGUAGE.md, "Tagged unions"), each with its
   kind and fix. *)
val union_switch_refusal : text:string -> Kava_types.union -> string
val union_field_missing_refusal : text:string -> key:string -> Kava_types.union -> string
val union_unnarrowed_refusal : text:string -> local:string -> key:string -> having:Kava_types.variant list -> Kava_types.union -> string
val union_closure_written_refusal : text:string -> local:string -> string
val union_path_refusal : text:string -> receiver_text:string -> key:string -> string
val union_tag_missing_refusal : tag:string -> Kava_types.union -> string
val union_literal_refusal : Kava_types.union -> string
val union_written_refusal : written:string -> Kava_types.union -> string
val union_compared_refusal : text:string -> string
val union_tag_never_refusal : text:string -> operator:Ast.binary_operator -> tag:string -> Kava_types.union -> string
val union_field_lacking_refusal : tag:string -> key:string -> Kava_types.union -> string
val union_field_extra_refusal : tag:string -> key:string -> Kava_types.union -> string
val union_taken_apart_refusal : Kava_types.union -> string
val union_tag_ordered_refusal : text:string -> operator:Ast.binary_operator -> string
val union_field_types_refusal : text:string -> local:string -> key:string -> Kava_types.union -> string
