exception Refused of Refusal.t

let refused (position : Source_position.t) refusal = raise (Refused { Refusal.rule = Typing; why = Typing_texts.class_refusal_text refusal; position })

let classes_named shape =
  let rec add names (shape : Kava_types.shape) =
    match shape with
    | Instance class_name -> class_name :: names
    | Array_of inner -> add names inner
    | Map_of (_, value) -> add names value
    | Record fields -> List.fold_left (fun names (_, field) -> add names field) names fields
    | Number | Whole _ | Text | Boolean | Big | Set_of _ | Union _ -> names
  in
  List.rev (add [] shape)

let token_text (reader : Reader_facts.t) index = Tokens.one_line reader.tokens reader.text ~first:index ~past:(Tokens.next index)

let field_owner (field : Reader_facts.typed_field) = Option.value field.class_name ~default:""

type own = Own_field of Kava_types.shape | Own_method of Source_position.t

let override_checked classes signatures ~class_name ~member_name ~own ~(position : Source_position.t) =
  match Class_table.class_named classes class_name with
  | Some { parent_name = Some parent; _ } -> (
    let field_above = Class_table.field_type classes ~class_name:parent member_name in
    let method_above = Class_table.inherited_method classes ~class_name:parent member_name in
    let signature_at (at : Source_position.t) = Hashtbl.find_opt signatures at.offset in
    match (own, field_above, method_above) with
    | Own_field shape, Some above, _ ->
      if not (Kava_types.equal shape above) then refused position (Field_redeclared { class_name; member_name; own = shape; inherited = above })
    | Own_field _, None, Some _ -> refused position (Field_over_method { class_name; member_name })
    | Own_method at, _, Some (above : Class_table.method_place) ->
      let mine = signature_at at and theirs = signature_at above.position in
      if not (Typing_shapes.is_same_signature mine theirs) then refused position (Method_retyped { class_name; member_name; own = mine; inherited = theirs })
    | Own_method _, Some _, None -> refused position (Method_over_field { class_name; member_name })
    | _ -> ())
  | _ -> ()

let field_value_checked (reader : Reader_facts.t) (field : Reader_facts.typed_field) =
  let here = (Tokens.get reader.tokens field.name_index).position in
  let field_name = token_text reader field.name_index in
  match field.value with
  | Uninitialized _ -> refused here (Field_valueless { owner = field_owner field; field_name; shape = field.shape })
  | Initialized stretch -> (
    let kind index = (Tokens.get reader.tokens index).kind in
    let first = kind stretch.first and second = kind (Tokens.next stretch.first) in
    let count = (stretch.past :> int) - (stretch.first :> int) in
    let is_integer_token (token : Lexer.token_kind) : bool = match token with Number (value, spelling) -> Typing_shapes.is_integer_literal value spelling | _ -> false in
    let is_fitting : bool =
      match (field.shape, first) with
      | Number, Number _ -> count = 1
      | Number, Punct "-" -> count = 2
      | Whole I32, Number (value, _) -> count = 1 && is_integer_token first && value <= Kava_integers.i32_range.high
      | Whole I32, Punct "-" -> (
        count = 2 && is_integer_token second && match second with Number (value, _) -> -.value >= Kava_integers.i32_range.low | _ -> false)
      | Whole I64, Number _ -> count = 1 && is_integer_token first
      | Whole I64, Punct "-" -> count = 2 && is_integer_token second
      | Text, (Text _ | Template_whole _) -> count = 1
      | Boolean, Name ("true" | "false") -> count = 1
      | Array_of _, Punct "[" -> count = 2 && second = Punct "]"
      | _ -> false
    in
    if not is_fitting then begin
      let is_negated : bool = first = Punct "-" in
      let literal = if is_negated then second else first in
      let written = Tokens.one_line reader.tokens reader.text ~first:stretch.first ~past:stretch.past in
      match (literal, field.shape) with
      | Number (value, Decimal), (Whole _ as shape) when Float.trunc value = value -> refused here (Field_misspelled { written; value; is_negated; shape })
      | _ -> refused here (Field_unliteral { owner = field_owner field; field_name; shape = field.shape; written })
    end)

let checked (reader : Reader_facts.t) (types : Tree_types.t) (resolved : Resolve.resolved_program) =
  let shapes =
    Long_lists.append (Long_lists.map (fun (mention : Tree_types.mention) -> mention.shape) types.mentions)
      (Long_lists.map (fun (field : Reader_facts.typed_field) -> field.shape) reader.typed_fields)
  in
  let names = Long_lists.concat_map classes_named shapes in
  let fields =
    Long_lists.map
      (fun (field : Reader_facts.typed_field) : Class_table.declared_field ->
        { owner = field_owner field; field_name = token_text reader field.name_index; shape = field.shape })
      reader.typed_fields
  in
  let classes =
    Class_table.table (Ast.as_block resolved.tree) resolved.classes ~fields ~mentioned:names
      ~signed:(Hashtbl.fold (fun offset _ signed -> offset :: signed) types.signatures [])
  in
  List.iter (field_value_checked reader) reader.typed_fields;
  List.iter
    (fun (field : Reader_facts.typed_field) ->
      override_checked classes types.signatures ~class_name:(field_owner field) ~member_name:(token_text reader field.name_index) ~own:(Own_field field.shape)
        ~position:(Tokens.get reader.tokens field.name_index).position)
    reader.typed_fields;
  List.iter
    (fun (facts : Class_table.class_facts) ->
      List.iter
        (fun (place : Class_table.method_place) ->
          override_checked classes types.signatures ~class_name:facts.class_name ~member_name:place.method_name ~own:(Own_method place.position) ~position:place.position)
        facts.methods)
    (Class_table.classes_in_order classes);
  classes

let checked_classes reader types resolved = match checked reader types resolved with classes -> Ok classes | exception Refused refusal -> Error refusal
