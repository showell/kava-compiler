open Known
module State = Typing_state

let numeric_shape (known : known) = match known with (Declared shape | Plain shape) when Typing_shapes.is_numeric shape -> Some shape | _ -> None

let literal_written (state : State.t) ~variable ~local ~text ~at ~is_bitwise typed =
  Hashtbl.replace state.literal_bitwise variable (is_bitwise && Option.value ~default:true (Hashtbl.find_opt state.literal_bitwise variable));
  let outer_target = state.literal_target in
  state.literal_target <- Some variable;
  let known = typed () in
  state.literal_target <- outer_target;
  (match (numeric_shape known, Hashtbl.find_opt state.literal_given variable) with
   | Some shape, None ->
     Hashtbl.replace state.literal_given variable { local_name = local; text; at; first = shape; widest = Meets shape };
     state.findings <- Given variable :: state.findings
   | Some shape, Some before ->
     let widest : State.literal_widest =
       match before.widest with
       | Meets wide -> ( match Typing_shapes.meeting_type wide shape with Some met -> Meets met | None -> Apart (wide, shape))
       | Apart _ as apart -> apart
     in
     Hashtbl.replace state.literal_given variable { before with widest }
   | None, _ -> (match known with Literal -> () | _ -> Hashtbl.replace state.literal_free variable ()));
  known

let declared_place state variable =
  Hashtbl.find_opt state.State.declared_places variable

let own_local_refusal state ~local ~variable ~typed ~(known : known) ~text =
  let what = match known with Plain given when Typing_shapes.is_changeable given -> Typing_texts.inferred_array_text | _ -> Typing_texts.known_text known in
  Typing_texts.own_local_refusal ~text ~what ~local ~typed ~declared:(declared_place state variable)

type written_as = Writes of string | Itself

let local_held (state : State.t) ~local ~variable ~shape ~(known : known) ~text ~written_as ~is_division ~at =
  let is_subclass : bool =
    match (known, shape) with Declared (Instance child), Kava_types.Instance ancestor -> Class_table.descends state.classes ~child ~ancestor | _ -> false
  in
  if not (is_subclass || Typing_shapes.is_fit known shape) then begin
    let is_number given : bool = Typing_shapes.is_numeric given && Typing_shapes.is_numeric shape in
    let at_source = match known with Declared given | Plain given -> is_number given | Literal -> false | Unassigned | Unknown _ -> true in
    let why =
      if at_source then
        let is_converted : bool = match known with Declared _ | Plain _ -> true | _ -> false in
        let converted = match written_as with Writes value when is_converted -> Writes value | _ -> Itself in
        let fit_text = match converted with Writes value -> value | Itself -> text in
        match Typing_texts.fit_refusal known { text = fit_text; is_division; place = "`" ^ local ^ "`"; shape; is_key_place = false } with
        | None -> None
        | Some why -> ( match converted with Writes value -> Some (Typing_texts.written_value_refusal ~written:text ~value ~local why) | Itself -> Some why)
      else Some (own_local_refusal state ~local ~variable ~typed:("is " ^ Typing_shapes.written_name shape) ~known ~text)
    in
    match why with Some why -> State.refused state at why | None -> ()
  end

let inferred_written (state : State.t) ~local ~variable ~shape ~(known : known) ~text ~at =
  match known with
  | Plain given when given = shape -> ()
  | Declared given when Typing_shapes.is_changeable given -> ()
  | _ ->
    let typed = "is an array written with no type (" ^ Typing_shapes.written_name shape ^ ")" in
    State.refused state at (own_local_refusal state ~local ~variable ~typed ~known ~text)

let join (one : known) (other : known) : known =
  match (one, other) with
  | Unassigned, _ -> other
  | _, Unassigned -> one
  | Unknown _, _ -> one
  | _, Unknown _ -> other
  | Literal, Literal -> Literal
  | Literal, Declared shape when Typing_shapes.is_numeric shape -> other
  | Declared shape, Literal when Typing_shapes.is_numeric shape -> one
  | Literal, Plain shape when Typing_shapes.is_numeric shape -> other
  | Plain shape, Literal when Typing_shapes.is_numeric shape -> one
  | Declared mine, Declared theirs when mine = theirs -> one
  | Declared mine, Plain theirs when Typing_shapes.is_same_scalar mine theirs -> one
  | Plain mine, Declared theirs when Typing_shapes.is_same_scalar mine theirs -> other
  | Plain mine, Plain theirs when mine = theirs -> one
  | (Declared mine | Plain mine), (Declared theirs | Plain theirs) when Option.is_some (Typing_shapes.numeric_meeting mine theirs) -> (
    let met = Option.get (Typing_shapes.numeric_meeting mine theirs) in
    match (one, other) with Plain _, Plain _ -> Plain met | _ -> Declared met)
  | _ -> Unknown { subject = Unnamed; why = Given_both (described one, described other) }

let kept_in_local (state : State.t) ~variable ~local ~(known : known) ~at =
  match known with
  | Declared shape when Typing_shapes.is_changeable shape -> (
    match State.variable_binding state variable with
    | Local (Declared agreed) when agreed = shape -> ()
    | binding ->
      let untyped =
        match binding with
        | Local (Plain _) -> "is an array written with no type"
        | Local Literal -> "starts as an integer literal, which gives it no type"
        | Local Unassigned -> "is declared with no value"
        | _ -> "has no type of its own"
      in
      State.refused state at (Typing_texts.kept_in_local_refusal ~local ~untyped shape))
  | _ -> ()

let kept_typed (state : State.t) ~(known : known) ~text ~place ~at =
  match known with
  | Declared shape when Typing_shapes.is_changeable shape -> State.refused state (at ()) (Typing_texts.kept_typed_refusal ~text:(text ()) shape place)
  | _ -> ()

let joined_kept (state : State.t) ~side ~(known : known) ~other ~(other_known : known) ~(joined : known) ~operator ~start_place =
  match (known, joined) with
  | Declared shape, Declared agreed when agreed = shape -> ()
  | _ ->
    let fix : join_fix =
      match (other, other_known) with
      | _, Declared theirs -> Other_type theirs
      | _, Plain theirs when not (Typing_shapes.is_changeable theirs) -> Other_type theirs
      | Ast.Name (local, Local { binding; _ }, _), _ when State.variable_binding state binding = Parameter -> Type_the_parameter local
      | Ast.Name (local, _, _), _ -> Type_the_name local
      | (Ast.Array_lit _ | Ast.Object_lit _), _ | _, Literal -> Type_the_place
      | _ -> Type_the_source
    in
    kept_typed state ~known ~text:(fun () -> Expression_text.spelling side) ~place:(Joined { other; operator; fix }) ~at:(fun () -> start_place side)
