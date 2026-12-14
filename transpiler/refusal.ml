(* A refusal: a construct the transpiler has no rule for yet. Every refusal
   of a run is collected, then printed together, grouped by [kind]. *)

(* Where the reader met a node it has no shape for. *)
type unread_place = In_type | In_pattern | In_expression | In_statement | In_module

type kind =
  | Unread of unread_place
  | Untyped_literal
  | Literal_of_type of Checked_type.t
  | Literal_past_62_bits of string  (** the literal's source text *)
  | Character_escape
  | String_escape
  | String_interpolation
  | Builtin_value of string  (** the Roc module it is qualified by: `Str` *)
  | Computed_call
  | Method_call
  | Method_on_type of Checked_type.t
  | Unknown_method of { library : string; method_name : string }
  | Field_read
  | Operator_on_type of Checked_type.t option
  | Match
  | Inner_lambda
  | Record_literal
  | Record_update
  | Anonymous_record of Checked_type.t
  | Try_suffix
  | Destructuring_let
  | Var_declaration
  | Var_read
  | Var_assignment
  | Return_statement
  | While_loop
  | For_loop
  | Local_annotation
  | Unknown_type of string  (** the Roc type's name *)
  | Type_with_parameters
  | Function_type_in_type
  | Pattern_parameter
  | Interpolation_of_type of Checked_type.t option
  | Var_capture
  | Return_without_handler
  | Lambda_result_untyped
  | Hoist_breaks_order
  | Unannotated_function
  | Reserved_name of string
  | Var_shadows_var of string  (** the var's name, `$` and all *)
  | Walk_binding_differs of string  (** the read, the walk's binding and Roc's Can's, as Can_bindings.disagreements says them *)
  | Var_in_pattern of string  (** the name, `$` and all *)
  | Option_tag_ambiguous of { tag : string; candidates : string list }
      (** a tag no one union was found for (its checked type is none, or a narrowing several unions hold) that several declared unions have, one of them an option (options.ml) *)
  | Empty_block
  | No_item_equality of Checked_type.t option
  | No_item_sum of Checked_type.t option  (** the list's type, whose items' plus the library lacks *)
  | Self_call_with_return
  | Nominal_function
  | Ambiguous_shape of string list  (** the declared types an anonymous shape could be *)
  | Grouped_field of string  (** the cut-over record whose OCaml holds the field inside another *)
  | Twin_of_cut_over of string  (** the cut-over type a declared record has the fields of *)
  | Private_name_bound of string  (** a file-level definition's name, which a pattern in the module binds too *)
  | Anonymous_type_in_tuple
  | Generalized_lambda of string  (** why the pass (generalized_lambdas.ml) can't type it *)
  | List_pattern_place

let place_text = function
  | In_type -> "a type"
  | In_pattern -> "a pattern"
  | In_expression -> "an expression"
  | In_statement -> "a statement"
  | In_module -> "a module item"

let kind_text = function
  | Unread place -> "unread: " ^ place_text place
  | Untyped_literal -> "a literal with no checked type"
  | Literal_of_type t -> "a number literal of type " ^ Checked_type.to_string t
  | Literal_past_62_bits raw -> "an integer literal whose magnitude is 2^62 or more (its sign aside), which OCaml's int does not hold as written: " ^ raw
  | Character_escape -> "a character literal with an escape"
  | String_escape -> "a string with a \\u escape"
  | String_interpolation -> "string interpolation"
  | Builtin_value qualifier -> "a builtin or another module's value, " ^ qualifier ^ ".*"
  | Computed_call -> "a call of a computed function"
  | Method_call -> "a method call"
  | Method_on_type t -> "a method call on " ^ Checked_type.to_string t
  | Unknown_method { library; method_name } -> "a method the support library lacks: " ^ library ^ "." ^ method_name
  | Field_read -> "a record field read"
  | Operator_on_type None -> "an operator on an untyped operand"
  | Operator_on_type (Some t) -> "an operator on " ^ Checked_type.to_string t
  | Match -> "a match"
  | Inner_lambda -> "a lambda inside a function"
  | Record_literal -> "a record"
  | Record_update -> "a record update"
  | Anonymous_record t -> "a record shape no alias declares: " ^ Checked_type.to_string t
  | Try_suffix -> "`?`"
  | Destructuring_let -> "a destructuring `=`"
  | Var_declaration -> "`var`"
  | Var_read -> "a read of a `var` variable"
  | Var_assignment -> "an assignment to a `var`"
  | Return_statement -> "`return`"
  | While_loop -> "`while`"
  | For_loop -> "`for`"
  | Local_annotation -> "a local annotation"
  | Unknown_type name -> "the type " ^ name
  | Type_with_parameters -> "a type with parameters"
  | Function_type_in_type -> "a function type inside a type"
  | Pattern_parameter -> "a parameter that is a pattern"
  | Interpolation_of_type None -> "an interpolated value with no checked type"
  | Interpolation_of_type (Some t) -> "an interpolated value of type " ^ Checked_type.to_string t
  | Var_capture -> "a lambda that reads or assigns a `var` it doesn't declare"
  | Return_without_handler -> "a `return` or `?` outside a function's own body (in a lambda or a value)"
  | Lambda_result_untyped -> "a lambda with a `return` or `?` whose result type has no written form, so its Early_return has no type"
  | Hoist_breaks_order ->
    "a `?` hoisted into a `let*` ahead of something to its left that may raise, assigns an outer var, or mentions a var the hoisted operands assign"
  | Reserved_name name -> "a Roc name generated code relies on: " ^ name
  | Var_in_pattern name -> "a pattern binding the var name `" ^ name ^ "` (a lambda's parameter, a branch's, a for's or a destructuring reassignment)"
  | Var_shadows_var variable -> "`var " ^ variable ^ "` declared where a `var " ^ variable ^ "` is already in scope"
  | Walk_binding_differs why -> "the walk's Roc scoping differs from Roc's Can: " ^ why
  | Option_tag_ambiguous { tag; candidates } ->
    "the tag " ^ tag ^ ", whose checked type names no one union (it has none, or it is a narrowing several unions hold), held by " ^ String.concat ", " candidates ^ ", where one is an option and another not, so neither `Some`/`None` nor a constructor can be chosen"
  | Empty_block -> "an empty block"
  | No_item_equality None -> "`contains` or `starts_with` on an untyped list"
  | No_item_equality (Some t) -> "`contains` or `starts_with` on " ^ Checked_type.to_string t
  | No_item_sum None -> "`List.sum` on an untyped list"
  | No_item_sum (Some t) -> "`List.sum` on " ^ Checked_type.to_string t
  | Nominal_function -> "a function inside a nominal type's `.{ }`"
  | Ambiguous_shape candidates -> "an anonymous union two declared types could be: " ^ String.concat ", " candidates
  | Self_call_with_return -> "a recursive call (itself or a mutual partner) from a function with a `return` or `?`"
  | Unannotated_function -> "a function with no annotation"
  | Grouped_field holder -> "a pattern or record update on fields " ^ holder ^ " holds inside one field"
  | Twin_of_cut_over cut_over -> "a record with the fields of the cut-over " ^ cut_over
  | Private_name_bound name -> "a pattern binding " ^ name ^ ", the name of a file-level definition of its module"
  | Anonymous_type_in_tuple -> "a record or union written inside a tuple type"
  | Generalized_lambda why -> "a lambda bound to a name, which Roc generalizes, with no one instance: " ^ why
  | List_pattern_place -> "a list pattern inside another pattern, or a match branch beside one that is neither a list pattern nor `_`"

let needed = function
  | Unread _ -> "a reading in transpiler/reader.ml for this node kind or arrangement"
  | Untyped_literal -> "the checker's type at this span"
  | Literal_of_type _ -> "a rule for this number type"
  | Literal_past_62_bits _ -> "none by design: OCaml's int holds below 2^62 (it reads a decimal 2^62 as min_int, and a hex literal up to 2^63 - 1 wrapped); a smaller value in the Roc, or the value built by the support library"
  | Character_escape -> "its escape's decoding"
  | String_escape -> "the \\u escape's decoding"
  | String_interpolation -> "`^` over the parts, each interpolated value a Str"
  | Builtin_value _ -> "the support library's name for it (docs/builtins.md)"
  | Computed_call -> "a rule for calling an expression"
  | Method_call -> "dispatch by the receiver's type: List -> Rlist, Str -> Rstr, a nominal type -> its module (decided)"
  | Method_on_type _ -> "a support library module for the receiver's type"
  | Unknown_method _ -> "the builtin in the support library and docs/builtins.md"
  | Field_read -> "the record's declared OCaml type, so a field two record types share is read from the right one"
  | Operator_on_type _ -> "the operand type's equality, order or checked arithmetic in the support library"
  | Match -> "pattern rules (tags, characters, wildcards) by the scrutinee's type"
  | Inner_lambda -> "the closure rule: refuse one capturing a `var` variable (decided), else `fun`"
  | Record_literal -> "a declared OCaml type for the record's shape (an alias's, or one named for its place)"
  | Record_update -> "`{ r with ... }` once the record has a declared type"
  | Anonymous_record _ -> "a type named for the record's place and role, with a marker (decided)"
  | Try_suffix -> "the function's `Return` exception and its error type, each callee's error mapped in (decided)"
  | Destructuring_let -> "pattern rules for a binding"
  | Var_declaration | Var_read | Var_assignment -> "the `var` rule: `ref`, `!x`, `x := ...` (decided)"
  | Return_statement -> "the function's `Return` exception, its body wrapped in a handler (decided)"
  | While_loop -> "`while ... do ... done`, with the `var` rule"
  | For_loop -> "an iteration over the list (Rlist.iter), with the `var` rule"
  | Local_annotation -> "a rule for annotations inside a block"
  | Unknown_type _ -> "a rule for this type"
  | Type_with_parameters -> "a parameterized OCaml type"
  | Function_type_in_type -> "a rule for function-typed fields"
  | Pattern_parameter -> "pattern rules for parameters"
  | Interpolation_of_type _ -> "interpolation is of Strs only: a `to_str` in the Roc"
  | Var_capture -> "none: refused by design; rewrite the Roc so the lambda takes the value"
  | Return_without_handler -> "a Return exception for the lambda or value"
  | Lambda_result_untyped -> "a checked result type for the lambda (an annotation on it or on what takes it)"
  | Hoist_breaks_order -> "the exception form, each `?` in place (the definition takes it by itself)"
  | Reserved_name _ -> "a rename in port/names.txt"
  | Var_in_pattern _ -> "a plain name in the pattern, assigned to the var after"
  | Var_shadows_var _ -> "none by design: one of the two renamed in the Roc (Roc warns of the shadowing)"
  | Walk_binding_differs _ -> "name_resolution (translate.ml) fixed to Roc's scoping, or the join (can_bindings.ml) fixed if Can's records were misread"
  | Option_tag_ambiguous _ -> "the checker's type at the tag's node, or a pass that tells the unions apart"
  | Empty_block -> "a block with a value"
  | No_item_equality _ -> "the item type's equality in the support library"
  | No_item_sum _ -> "the item type's checked plus in the support library, and a row in translate.ml's summed_items"
  | Ambiguous_shape _ -> "a names.txt line, or one of the declarations merged"
  | Nominal_function -> "a line in port/names.txt naming it (`Ast.Expression.is_eq expression_is_eq`)"
  | Self_call_with_return -> "none by design: the Return handler would cost Roc's tail call and can overflow the stack; a loop in the Roc"
  | Unannotated_function -> "an annotation in the Roc, which gives the OCaml its types"
  | Grouped_field _ -> "a rule in translate.ml for the grouped field here (port/cut_over_shapes.txt)"
  | Twin_of_cut_over _ -> "a `Type is Type` line in port/cut_over_shapes.txt, or a record of other fields"
  | Private_name_bound _ -> "none by design: one of the two renamed in the Roc, so an unqualified read names one definition"
  | Anonymous_type_in_tuple -> "a declared alias for it in the Roc, or the naming passes (anonymous_types.ml, local_records.ml) walking tuple items"
  | Generalized_lambda _ -> "one closed instance type at its reads (generalized_lambdas.ml), or an annotation in the Roc"
  | List_pattern_place -> "a rule in translate.ml's match_patterns for this place, or a match of list patterns and `_` alone in the Roc"

type t = {
  kind : kind;
  roc_kind : string;  (** roc-ast's kind for the node, printed only *)
  node_id : int;
  span : Span.t option;
}

type collector = { mutable refusals_reversed : t list }

let collector () = { refusals_reversed = [] }

let refuse collector kind (node : _ Syntax.located) =
  collector.refusals_reversed <-
    { kind; roc_kind = node.roc_kind; node_id = node.id; span = node.span } :: collector.refusals_reversed

let all collector = List.rev collector.refusals_reversed

(* The counts alone, most frequent first. *)
let grouped refusals =
  let kinds = List.sort_uniq compare (List.map (fun r -> r.kind) refusals) in
  let counted = List.map (fun kind -> (kind, List.filter (fun r -> r.kind = kind) refusals)) kinds in
  List.stable_sort (fun (_, a) (_, b) -> compare (List.length b) (List.length a)) counted

(* The report: each kind with its count and what it needs, most frequent
   first, then each refusal's place and the Roc line it starts on. *)
let print_report ~file_name ~source_lines refusals =
  let line_text n =
    if n >= 1 && n <= Array.length source_lines then String.trim source_lines.(n - 1) else ""
  in
  let groups = grouped refusals in
  Printf.printf "refusals in %s: %d in %d kinds\n" file_name (List.length refusals) (List.length groups);
  List.iter
    (fun (kind, instances) ->
      Printf.printf "\n%4d  %s\n      needs: %s\n" (List.length instances) (kind_text kind) (needed kind);
      List.iter
        (fun r ->
          match r.span with
          | Some span ->
            Printf.printf "      %s:%s %s: %s\n" file_name (Span.to_string span) r.roc_kind (line_text span.start.line)
          | None -> Printf.printf "      %s: node %d (no span) %s\n" file_name r.node_id r.roc_kind)
        instances)
    groups
