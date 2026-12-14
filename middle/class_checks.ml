(* Typing's checks of classes before its walk. Roc oracle: KavaTypingClasses. *)

exception Refused of Refusal.t

let refused (position : Lexer.source_position) why = raise (Refused { Refusal.rule = Typing; why = "type: " ^ why; position })

let classes_named shape =
  let rec add names (shape : Kava_types.shape) =
    match shape with
    | Instance class_name -> class_name :: names
    | Array_of inner -> add names inner
    | Map_of (_, value) -> add names value
    | Record fields -> List.fold_left (fun names (_, field) -> add names field) names fields
    | Number | Whole _ | Text | Boolean | Big | Set_of _ -> names
  in
  List.rev (add [] shape)

(* TypeScript's type names that KavaScript has no type for, named apart so
   the refusal says to write the value's own type. *)
let typescript_only_names = [ "any"; "unknown"; "object"; "never"; "undefined"; "null"; "symbol" ]

(* Where a written type stands: a name's or a function's token, by its
   offset, or a field's name, by its index. Read only for a refusal. *)
type place = Offset of int | Token of Tokens.index

let position_placed (reader : Reader_facts.t) = function
  | Token index -> (Tokens.get reader.tokens index).position
  | Offset offset -> (
    match Tokens.index_at_offset reader.tokens offset with
    | Some index -> (Tokens.get reader.tokens index).position
    | None -> invalid_arg (Printf.sprintf "Class_checks: no token starts at byte %d" offset))

let token_text (reader : Reader_facts.t) index = Tokens.one_line reader.tokens reader.text ~first:index ~past:(Tokens.next index)

let field_owner (field : Reader_facts.typed_field) = Option.value field.class_name ~default:""

(* A reader's signature as typing reads it. *)
let function_types (signature : Reader_facts.signature) : Typing_shapes.function_types =
  { name = None;
    parameters =
      Long_lists.map
        (fun (parameter : Reader_facts.signed_parameter) : Typing_shapes.parameter_types ->
          { name = (match parameter.name with Named name -> name | Patterned -> "");
            shape = (match parameter.shape with Typed typed -> Some typed.shape | Untyped -> None);
            is_rest = parameter.is_rest })
        signature.parameters;
    result = (match signature.result with Typed_result typed -> Typed_result typed.shape | Void_result -> Void_result | Untyped_result -> Untyped_result) }

let rest_mark (parameter : Typing_shapes.parameter_types) = if parameter.is_rest then "..." else ""

let signature_text method_name (found : Typing_shapes.function_types option) =
  match found with
  | Some types ->
    let parameters =
      Long_lists.map
        (fun (parameter : Typing_shapes.parameter_types) ->
          let named = rest_mark parameter ^ parameter.name in
          match parameter.shape with Some shape -> named ^ ": " ^ Kava_types.spelling shape | None -> named)
        types.parameters
    in
    let result = match types.result with Typed_result shape -> ": " ^ Kava_types.spelling shape | Void_result -> ": void" | Untyped_result -> "" in
    "`" ^ method_name ^ "(" ^ String.concat ", " parameters ^ ")" ^ result ^ "`"
  | None -> "untyped"

(* A signature's types alone, its parameters' names left out, a rest
   marked (KavaTypingClasses.signature_types). *)
let signature_types (found : Typing_shapes.function_types option) =
  match found with
  | Some types ->
    let parameters =
      Long_lists.map
        (fun (parameter : Typing_shapes.parameter_types) -> rest_mark parameter ^ match parameter.shape with Some shape -> Kava_types.spelling shape | None -> "?")
        types.parameters
    in
    let result = match types.result with Typed_result shape -> Kava_types.spelling shape | Void_result -> "void" | Untyped_result -> "?" in
    "(" ^ String.concat ", " parameters ^ "):" ^ result
  | None -> "untyped"

(* A member a class writes: a field of its type, or a method, by its
   function's position. *)
type own = Own_field of Kava_types.shape | Own_method of Lexer.source_position

(* A SUBCLASS'S MEMBER KEEPS ITS PARENT'S TYPES (KavaTypingClasses.overrides_checked). *)
let override_checked classes signatures ~class_name ~member_name ~own ~(position : Lexer.source_position) =
  match Class_table.class_named classes class_name with
  | Some { parent_name = Some parent; _ } -> (
    let field_above = Class_table.field_type classes ~class_name:parent member_name in
    let method_above = Class_table.inherited_method classes ~class_name:parent member_name in
    let refuse why = refused position ("`" ^ class_name ^ "." ^ member_name ^ "` " ^ why) in
    let keeps = "a subclass's member keeps its parent's types" in
    let signature_at (at : Lexer.source_position) = Hashtbl.find_opt signatures at.offset in
    match (own, field_above, method_above) with
    | Own_field shape, Some above, _ ->
      if not (Kava_types.equal shape above) then
        refuse ("is `" ^ Kava_types.spelling shape ^ "`, and the field it redeclares is `" ^ Kava_types.spelling above ^ "`: " ^ keeps)
    | Own_field _, None, Some _ -> refuse ("is a field, and `" ^ member_name ^ "` above it a method: " ^ keeps ^ ": rename one")
    | Own_method at, _, Some (above : Class_table.method_place) ->
      let mine = signature_at at and theirs = signature_at above.position in
      if signature_types mine <> signature_types theirs then
        refuse ("is " ^ signature_text member_name mine ^ ", and the method it overrides is " ^ signature_text member_name theirs ^ ": " ^ keeps)
    | Own_method _, Some _, None -> refuse ("is a method, and `" ^ member_name ^ "` above it a field: " ^ keeps ^ ": rename one")
    | _ -> ())
  | _ -> ()

(* A declared field's value: a literal of its type
   (KavaTypingClasses.field_value_checked). *)
let field_value_checked (reader : Reader_facts.t) (field : Reader_facts.typed_field) =
  let here = (Tokens.get reader.tokens field.name_index).position in
  let field_name = token_text reader field.name_index in
  let declared = field_name ^ ": " ^ Typing_shapes.written_name field.shape in
  match field.value with
  | Uninitialized _ -> refused here ("`" ^ field_owner field ^ "`'s field `" ^ field_name ^ "` has no value: write `" ^ declared ^ " = <a literal>;`")
  | Initialized stretch -> (
    let kind index = (Tokens.get reader.tokens index).kind in
    let first = kind stretch.first and second = kind (Tokens.next stretch.first) in
    let count = (stretch.past :> int) - (stretch.first :> int) in
    (* An integer field's literal is spelled as an integer, after its `-` too. *)
    let is_integer_token (token : Lexer.token_kind) : bool = match token with Number (value, spelling) -> Typing_shapes.is_integer_literal value spelling | _ -> false in
    let is_fitting : bool =
      match (field.shape, first) with
      | Number, Number _ -> count = 1
      | Number, Punct "-" -> count = 2
      | Whole I32, Number (value, _) -> count = 1 && is_integer_token first && value <= Kava_integers.i32_range.high
      (* After a `-`, the negated value is held to i32's range too: the Roc
         tests none there, and accepted `-3000000000`. *)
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
      let value_text = Tokens.one_line reader.tokens reader.text ~first:stretch.first ~past:stretch.past in
      match (literal, field.shape) with
      | Number (value, Decimal), (Whole _ as shape) when Float.trunc value = value ->
        let whole = (if is_negated then "-" else "") ^ Expression_text.number_text value in
        let spelled = "is spelled with a decimal point or an exponent" in
        let takes = "an " ^ Typing_shapes.written_name shape ^ " takes an integer literal" in
        refused here ("`" ^ value_text ^ "` " ^ spelled ^ ", and " ^ takes ^ ": write `" ^ whole ^ "`")
      | _ ->
        let owned = "`" ^ field_owner field ^ "`'s field `" ^ field_name ^ "` is given `" ^ value_text ^ "`" in
        let rule = "a declared field's value is a literal of its type" in
        let set_it = "set `this." ^ field_name ^ " = " ^ value_text ^ "` in the constructor" in
        refused here (owned ^ ", and " ^ rule ^ ": write `" ^ declared ^ " = <a literal>;` and " ^ set_it)
    end)

let checked (reader : Reader_facts.t) (resolved : Resolve.resolved_program) =
  (* Each type written, at the place of what it types: a name's, a
     function's, a declared field's. *)
  let placed_newest_first =
    List.fold_left (fun placed (typed : Reader_facts.typed_name) -> (typed.shape, Offset typed.name_offset) :: placed) [] reader.typed_names
  in
  let placed_newest_first =
    List.fold_left
      (fun placed (signature : Reader_facts.signature) ->
        let at = Offset signature.function_offset in
        let placed =
          List.fold_left
            (fun placed (parameter : Reader_facts.signed_parameter) -> match parameter.shape with Typed typed -> (typed.shape, at) :: placed | Untyped -> placed)
            placed signature.parameters
        in
        match signature.result with Typed_result typed -> (typed.shape, at) :: placed | Void_result | Untyped_result -> placed)
      placed_newest_first reader.signatures
  in
  let placed_newest_first =
    List.fold_left (fun placed (field : Reader_facts.typed_field) -> (field.shape, Token field.name_index) :: placed) placed_newest_first reader.typed_fields
  in
  let places =
    List.fold_left
      (fun places (shape, at) -> List.fold_left (fun places class_name -> (class_name, at) :: places) places (List.rev (classes_named shape)))
      [] placed_newest_first
  in
  let fields =
    Long_lists.map
      (fun (field : Reader_facts.typed_field) : Class_table.declared_field ->
        { owner = field_owner field; field_name = token_text reader field.name_index; shape = field.shape })
      reader.typed_fields
  in
  let classes =
    Class_table.table resolved.tree resolved.classes ~fields ~mentioned:(Long_lists.map fst places)
      ~signed:(Long_lists.map (fun (signature : Reader_facts.signature) -> signature.function_offset) reader.signatures)
  in
  List.iter
    (fun (class_name, at) ->
      let position = position_placed reader at in
      if class_name = "void" then refused position "`void` is only a function's result, written `): void`; a value has a type: name it";
      if List.mem class_name typescript_only_names then
        refused position
          ("`" ^ class_name ^ "` is TypeScript's, and KavaScript has no such type: write the value's own type, "
          ^ "a scalar (`number`, `i64`, `string`, ...), an array, a record or a class");
      if Class_table.class_named classes class_name = None then
        refused position ("`" ^ class_name ^ "` names no class of this program: declare `class " ^ class_name ^ "`, or name a class it declares"))
    places;
  List.iter (field_value_checked reader) reader.typed_fields;
  (* Each function's signature by its written offset, the first given. *)
  let signatures = Hashtbl.create 16 in
  List.iter
    (fun (signature : Reader_facts.signature) ->
      if not (Hashtbl.mem signatures signature.function_offset) then Hashtbl.replace signatures signature.function_offset (function_types signature))
    reader.signatures;
  List.iter
    (fun (field : Reader_facts.typed_field) ->
      override_checked classes signatures ~class_name:(field_owner field) ~member_name:(token_text reader field.name_index) ~own:(Own_field field.shape)
        ~position:(Tokens.get reader.tokens field.name_index).position)
    reader.typed_fields;
  List.iter
    (fun (facts : Class_table.class_facts) ->
      List.iter
        (fun (place : Class_table.method_place) ->
          override_checked classes signatures ~class_name:facts.class_name ~member_name:place.method_name ~own:(Own_method place.position) ~position:place.position)
        facts.methods)
    (Class_table.classes_in_order classes);
  classes

let checked_classes reader resolved = match checked reader resolved with classes -> Ok classes | exception Refused refusal -> Error refusal
