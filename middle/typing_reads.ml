open Known
module State = Typing_state

let item_read (state : State.t) ~code ~(object_known : known) ~key ~(key_known : known) ~at ~span ~is_loan =
  let key_type =
    match key_known with
    | (Declared found | Plain found) when Typing_shapes.is_integer found -> `Integer
    | Literal -> `Integer
    | Declared found | Plain found -> `Typed found
    | _ -> `Untyped
  in
  match (object_known, key_type) with
  | Declared (Array_of item), `Integer when is_loan || Typing_shapes.is_read_by_index item ->
    State.add_trap state ~at ~span ~operator:at ~operation:(Item_trap Indexed);
    Declared item
  | (Declared Text | Plain Text), `Integer ->
    State.add_trap state ~at ~span ~operator:at ~operation:(Item_trap Text_read);
    ( match object_known with Declared _ -> Declared Text | _ -> Plain Text)
  | (Declared (Array_of _) | Declared Text | Plain Text), `Typed found ->
    if (match key_known with Declared Number -> true | _ -> false) then
      State.refused state at (Typing_texts.read_index_refusal ~written:(Expression_text.spelling code) ~key:(Expression_text.spelling key) found);
    unknown (Written code) (Index_not_integer (key, found))
  | Declared (Array_of _), _ -> (
    match key_known with
    | Unknown { subject; why = Untyped_object_literal } -> unknown subject Untyped_object_literal
    | _ -> unknown (Written code) (Index_unknown key))
  | _ ->
    let rec root (code : Ast.expression) = match code with Index { receiver; _ } -> root receiver | _ -> code in
    unknown (Written code) (Item_of_untyped_array (root code))

type agreed = Agreed of Kava_types.shape | Literals_alone | Disagreed

let agreed_item (items : Ast.element list) (given : known list) =
  let rec agree agreed literals items given =
    match (items, given) with
    | [], _ | _, [] -> (
      match agreed with
      | Some item when List.for_all (fun value -> Typing_shapes.is_literal_value value item) literals -> Agreed item
      | None when literals <> [] -> Literals_alone
      | _ -> Disagreed)
    | (element : Ast.element) :: items, (known : known) :: given -> (
      let scalar = match known with (Declared shape | Plain shape) when not (Typing_shapes.is_changeable shape) -> Some shape | _ -> None in
      match (element, scalar) with
      | Single (Number (value, _, _)), _ when known = Literal -> agree agreed (value :: literals) items given
      | Single _, Some shape -> (
        match agreed with
        | None -> agree (Some shape) literals items given
        | Some before when before = shape -> agree agreed literals items given
        | Some _ -> Disagreed)
      | _ -> Disagreed)
  in
  agree None [] items given

let rec literal (state : State.t) ~at ~value ~(spelling : Lexer.spelling) ~(want : want) =
  let known = literal_known state ~value ~spelling ~want in
  State.add_literal_shape state at known;
  known

and literal_known (state : State.t) ~value ~(spelling : Lexer.spelling) ~(want : want) =
  if not (Typing_shapes.is_integer_literal value spelling) then begin
    let is_whole_decimal : bool = spelling = Decimal && Float.trunc value = value in
    match want with
    | Want shape when is_whole_decimal && Typing_shapes.is_integer shape ->
      State.refused state state.here (Typing_texts.decimal_literal_refusal shape value);
      Declared shape
    | _ -> Plain Number
  end
  else
    match want with
    | Want shape when Typing_shapes.is_negative_zero value && Typing_shapes.is_integer shape ->
      State.refused state state.here (Typing_texts.negative_zero_refusal shape);
      Declared shape
    | Want Number -> Declared Number
    | Want (Whole I32) ->
      if not (Typing_shapes.is_literal_value value (Whole I32)) then State.refused state state.here (Typing_texts.i32_literal_range_refusal value);
      Declared (Whole I32)
    | Want (Whole I64) -> Declared (Whole I64)
    | _ -> Literal

let literal_local (state : State.t) ~local ~variable ~(want : want) =
  match (state.literal_target, want) with
  | Some target, Want shape when target = variable && Typing_shapes.is_numeric shape -> Declared shape
  | Some target, _ when target = variable -> Literal
  | _ ->
    (match want with
     | Want shape when Typing_shapes.is_numeric shape ->
       let before = Option.value ~default:[] (Hashtbl.find_opt state.literal_wanted variable) in
       Hashtbl.replace state.literal_wanted variable (shape :: before)
     | _ -> ());
    unknown (Named local) Starts_as_literal

let name_read (state : State.t) ~local ~(slot : Ast.slot) ~at ~want =
  match slot with
  | Local { binding = variable; _ } -> (
    match State.Bindings.find_opt variable state.pending with
    | Some declared_at ->
      State.refused state at (Typing_texts.read_early_refusal local declared_at);
      unknown (Named local) Read_early
    | None -> (
      match State.variable_binding state variable with
      | Typed shape -> Declared shape
      | Parameter -> unknown (Named local) Untyped_parameter
      | Callable signature ->
        if State.has_typed_parameter signature then State.refused state at (Typing_texts.function_value_refusal local);
        unknown (Named local) Is_function
      | Local Literal -> literal_local state ~local ~variable ~want
      | Local Unassigned -> unknown (Named local) Declared_valueless
      | Local (Unknown { subject = Unnamed; why }) -> unknown (Named local) why
      | Local known -> known))
  | Global _ when local = "Infinity" || local = "NaN" || Builtin_table.is_constant (Of_global local) -> Plain Number
  | _ when (local = "globalThis" || local = "global") && State.is_typed_code state ->
    State.refused state at (Typing_texts.global_read_refusal local);
    unknown (Named local) Builtin
  | Global _ -> unknown (Named local) Builtin
  | Unresolved | Undeclared -> unknown (Named local) Declared_nowhere

let side_unknown code ~subject ~why = match subject with Unnamed -> unknown (Written code) why | _ -> unknown subject why
