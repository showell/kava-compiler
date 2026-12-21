val i64_to_number_why : string

val subject_text : Known.subject -> string

val described_text : Known.described -> string

val known_text : Known.known -> string

val reason : Known.unknowing -> string

type fitting = { text : string; is_division : bool; place : string; shape : Kava_types.shape; is_key_place : bool }

val fit_refusal : Known.known -> fitting -> string option

val fix : Known.known -> fitting -> string

val pattern_write_refusal : string -> Kava_types.shape -> string

val function_name_text : Known.function_name -> string

val join_operator_text : Known.join_operator -> string

val untyped_place_text : Known.untyped_place -> string

val function_type_missing : string
val closure_fix : string
val passed_function_fix : string
val typed_root_fix : string -> string

val fraction_why : string

val power_allowed : string

val reserved_name_refusal : string -> string


val comparator_name : string

val operator_verb : Ast.binary_operator -> string

val compound_text : Ast.binary_operator -> string

val signature_text : string -> Typing_shapes.function_types option -> string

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

val class_refusal_text : class_refusal -> string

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
val shared_arguments_refusal : function_name:string -> first:string -> second:string -> first_text:string -> second_text:string -> string

val spread_parameters_refusal : string -> string
val argument_count_refusal : function_name:string -> parameters:int -> arguments:int -> string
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

val void_value_refusal : callee:string -> is_said:bool -> string

val result_place : Known.function_name -> string
val expect_refusal : text:string -> Known.known -> string
val unmet_expect_refusal : string

val wrap_i64_refusal : string
val two_values_refusal : string -> string
val integer_quotient_refusal : text:string -> Known.known -> string
val one_value_refusal : string -> string
val conversion_value_refusal : said:string -> string -> string
val numberless_text : string -> string
val wrap_value_refusal : string -> string

val items_handed_refusal : text:string -> Kava_types.shape -> string
val comparator_unseen_refusal : text:string -> Kava_types.shape -> string
val concat_scalar_refusal : text:string -> argument:string -> string
val unknown_array_method_refusal : string -> Kava_types.shape -> string
val comparator_parameters_refusal : string
val array_slot_refusal : parameter:string option -> Kava_types.shape -> string
val rest_slot_refusal : Kava_types.shape -> string
val callback_placed_refusal : string -> Kava_types.shape -> string

val typed_member_write_refusal : written:string -> object_text:string -> string -> string
val array_property_refusal : key:string -> Kava_types.shape -> string
val stepped_field_refusal : written:string -> Kava_types.shape -> string
val read_index_refusal : written:string -> key:string -> Kava_types.shape -> string
val store_index_refusal : written:string -> key:string -> string
val item_changed_refusal : written:string -> Kava_types.shape -> string

val stepped_text : Ast.step -> string -> string

val unknown_collection_method_refusal : text:string -> method_name:string -> owner:Kava_types.shape -> known:string -> string
val map_methods_known : string
val set_methods_known : string

val changeable_parts_refusal : Kava_types.shape -> string
val method_taken_refusal : key:string -> string -> string
val pattern_place_refusal : written:string -> target:Ast.target -> Kava_types.shape -> string
val shared_field_refusal : text:string -> field_name:string -> string
val other_record_refusal : text:string -> Kava_types.shape -> Kava_types.shape -> string
val record_spread_refusal : string -> string
val unrecorded_text : text:string -> Kava_types.shape -> string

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
