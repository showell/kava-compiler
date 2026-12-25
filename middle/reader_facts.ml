type code = Ordinary | Ghostly | Clausal

type role =
  | Read
  | Assigned
  | Updated
  | Bound
  | Field
  | Field_written
  | Shorthand
  | Handed

type use = { name : string; index : Tokens.index; role : role; code : code }

type stretch = { first : Tokens.index; past : Tokens.index }

type typed = { shape : Kava_types.shape; written : string }

type parameter_name = Named of string | Patterned

type parameter_type = Typed of typed | Untyped

type parameter = { name : parameter_name; shape : parameter_type; hold : Kava_types.hold; rest : bool; index : Tokens.index }

type result_type = Typed_result of typed | Void_result | Untyped_result

type loop_body = { keyword : Tokens.index; body : stretch }

type charge = Called of string | Spread | Grown of string | Grown_by of string

type charged_site = { index : Tokens.index; charge : charge }

type sized_class = Logarithmic | Linear | Linearithmic | Quadratic | Cubic

type claim_over = Constant | Over of { sized_class : sized_class; size : Claim_sizes.claim_size }

type claim = { over : claim_over; cost_word : Tokens.index }

type function_kind = Function | Method | Constructor | Arrow

type body_bytes = Framed of { open_offset : int; close_offset : int } | Unframed

type costed = {
  function_name : string option;
  claim : claim;
  body : body_bytes;
  kind : function_kind;
  parameters : parameter list;
  is_result_said : bool;
  binding_name : string option;
}

type declared_function = { name : string; body : stretch }

type typed_body = { body : stretch; is_typed : bool }

type owned_declaration = { name_offset : int; is_fixed : bool }

type parameter_hold = { parameter : parameter_name; hold : Kava_types.hold }

type parameter_holds = { function_offset : int; holds : parameter_hold list }

type argument_hold = { argument_offset : int; hold : Kava_types.hold }

type drafted_addition =
  | Type_annotation of { written : string }
  | Invariant_clause
  | Cubic_claim
  | Loop_cost

type draft = { addition : drafted_addition; index : Tokens.index }

type clause_word = Requires | Ensures

type proved_clause = { word : clause_word; text : string; word_index : Tokens.index }

type contracted_parameter = { name : parameter_name; shape : parameter_type }

type contracted = {
  function_offset : int;
  function_name : string option;
  parameters : contracted_parameter list;
  clauses : proved_clause list;
}

type typed_name = { name_offset : int; shape : Kava_types.shape; written : string }

type typed_make = { made_offset : int; shape : Kava_types.shape; written : string }

type signed_parameter = { name : parameter_name; shape : parameter_type; is_rest : bool }

type signature = { function_offset : int; parameters : signed_parameter list; result : result_type }

type typed_parameter = { name_offset : int; shape : Kava_types.shape }

type field_value = Initialized of stretch | Uninitialized of { type_past : Tokens.index }

type typed_field = { class_name : string option; name_index : Tokens.index; shape : Kava_types.shape; value : field_value }

type tree_cut = { start : int; stop : int }

type cut = Cut_for_both of Edits.span | Cut_for_vm of Edits.span

type t = {
  file : string;
  tokens : Tokens.t;
  text : string;
  strip_cuts : cut list;
  uses : use list;
  constants : Tokens.index list;
  ghost_names : string list;
  ghost_fields : string list;
  loops : stretch list;
  bodies : stretch list;
  loop_bodies : loop_body list;
  sites : charged_site list;
  cost_claims : costed list;
  loop_claim_words : Tokens.index list;
  sized_functions : string list;
  declared_functions : declared_function list;
  bodies_typed : typed_body list;
  owned_declared : owned_declaration list;
  parameter_holds : parameter_holds list;
  argument_holds : argument_hold list;
  owned_results : int list;
  drafted : draft list;
  contracted_functions : contracted list;
  typed_names : typed_name list;
  typed_makes : typed_make list;
  signatures : signature list;
  typed_parameters : typed_parameter list;
  typed_fields : typed_field list;
  tree_cuts : tree_cut list;
}

let drafted_text = function
  | Type_annotation { written } -> "a type (`: " ^ written ^ "`)"
  | Invariant_clause -> "`invariant`"
  | Cubic_claim -> "a `cost cubic(...)` claim"
  | Loop_cost -> "a loop's `cost`"
let tree_cut_spans t =
  List.filter_map (fun (cut : tree_cut) -> if cut.stop < cut.start then None else Some { Edits.start = cut.start; stop = cut.stop }) t.tree_cuts

let cut_span (cut : cut) = match cut with Cut_for_both span | Cut_for_vm span -> span

let vm_spans (t : t) = Long_lists.map cut_span t.strip_cuts

let parser_spans (t : t) = List.filter_map (fun (cut : cut) -> match cut with Cut_for_both span -> Some span | Cut_for_vm _ -> None) t.strip_cuts
