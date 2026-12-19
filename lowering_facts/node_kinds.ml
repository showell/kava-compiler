open Ast

let is_comparison operator : bool =
  match operator with
  | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal -> true
  | Add | Subtract | Multiply | Divide | Remainder | Power | Bit_and | Bit_or | Bit_exclusive_or | Shift_left
  | Shift_right | Shift_right_unsigned -> false

let is_bitwise operator : bool =
  match operator with
  | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned -> true
  | Add | Subtract | Multiply | Divide | Remainder | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal
  | Greater | Greater_or_equal -> false

let site_kind (facts : Program_facts.t) operation position ~what ~expected =
  if not facts.is_judged then (match expected with Some k -> Some k | None -> Some Value_kind.Number)
  else
    let site : Typing_facts.site = { operation; position } in
    match Typing_facts.Site_map.find_opt site facts.typing.operation_shapes with
    | None when Typing_facts.Site_map.mem site facts.typing.unknown_sites -> None
    | None -> Facts_refusal.refuse ~at:position (what ^ " typing proves no shape for")
    | Some shape -> (
        let proved = Value_kind.of_shape shape in
        match expected with
        | Some k when proved <> Some k ->
            failwith (Printf.sprintf "kava bug: typing's %s at line %d, column %d disagrees with its operands' kind"
                        what position.line position.column)
        | _ -> proved)

let operator_kind (facts : Program_facts.t) operation position ~what ~expected ~(own : Value_kind.t) =
  let is_untyped : bool = (not facts.is_judged) || not (Typing_facts.Site_map.mem { operation; position } facts.typing.operation_shapes) in
  if is_untyped then Some own else site_kind facts operation position ~what ~expected

let own_arithmetic (k : Value_kind.t) : Value_kind.t = match k with Integer -> Number | k -> k

let literal_kind (facts : Program_facts.t) position : Value_kind.t option =
  match Typing_facts.Position_map.find_opt position facts.typing.literal_shapes with
  | Some shape -> Value_kind.of_shape shape
  | None -> None

let to_int32 (f : float) : float =
  let m = Float.rem (Float.trunc f) 4294967296.0 in
  let m = if m < 0.0 then m +. 4294967296.0 else m in
  if m >= 2147483648.0 then m -. 4294967296.0 else m

let is_safe_whole (f : float) : bool = Float.is_integer f && Float.abs f <= 9007199254740991.0

let tag_kind : Value_kind.t =
  match Value_kind.of_shape Union_facts.tag_shape with Some k -> k | None -> invalid_arg "Node_kinds: a union's tag of no kind"

let rec wantless_kind (facts : Program_facts.t) (f : float) (position : Lexer.source_position) : Value_kind.t option =
  match Hashtbl.find_opt facts.wantless position.offset with
  | Some Bitwise_operand -> Some Value_kind.Integer
  | Some Index_key when is_safe_whole f -> Some Value_kind.Integer
  | Some (Case_of discriminant) when is_safe_whole f -> (
      match natural facts discriminant with Some Value_kind.Integer -> Some Value_kind.Integer | _ -> None)
  | Some (Answer_of binding) when is_safe_whole f -> (
      match Program_facts.result_kind facts binding with Some (Value_kind.Integer | Value_kind.Number as k) -> Some k | _ -> None)
  | Some (Index_key | Case_of _ | Answer_of _) | None -> None

and natural (facts : Program_facts.t) (e : expression) : Value_kind.t option =
  match Program_facts.Node_table.find_opt facts.kinds e with
  | Some k -> k
  | None ->
      let k = computed_kind facts e in
      Program_facts.Node_table.replace facts.kinds e k;
      k

and computed_kind (facts : Program_facts.t) (e : expression) : Value_kind.t option =
  match e with
  | Number (_, spelling, { origin = Desugared; _ }) -> Some (match spelling with Lexer.Integer -> Value_kind.Integer | Lexer.Decimal -> Value_kind.Number)
  | Number (f, _, position) when Hashtbl.find_opt facts.wantless position.offset = Some Program_facts.Bitwise_operand -> wantless_kind facts f position
  | Number (f, _, position) -> (match literal_kind facts position with Some k -> Some k | None -> wantless_kind facts f position)
  | Unary { operator = Negate; operand = Number _ as literal; _ } -> natural facts literal
  | Boolean _ -> Some Value_kind.Boolean
  | Text _ | Template _ -> Some Value_kind.Text
  | Name (("NaN" | "Infinity"), Global _, _) -> Some Value_kind.Number
  | Name (_, Local { binding; _ }, _) -> Program_facts.binding_kind facts binding
  | Unary { operator; operand; position } -> (
      let numeric own_of =
        match natural facts operand with
        | None -> None
        | Some k as expected -> operator_kind facts Typing_facts.Unary_operation position ~what:"a unary operation" ~expected ~own:(own_of k)
      in
      match operator with
      | Not -> Some Value_kind.Boolean
      | Type_of -> Some Value_kind.Text
      | Bit_not -> numeric (fun _ -> Value_kind.Integer)
      | Negate -> numeric own_arithmetic
      | Plus -> numeric (fun k -> k))
  | Binary { operator; _ } when is_comparison operator -> Some Value_kind.Boolean
  | Binary { operator; left; right; position; _ } ->
      binary_kind facts operator position ~left ~right (lazy (natural facts left)) (lazy (natural facts right))
  | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; _ } -> Some (Value_kind.Array Kava_types.Text)
  | Member { receiver = Name ("Math", Global _, _); key = "PI" | "E"; _ } -> Some Value_kind.Number
  | Member { key = "tag"; _ } when tag_read_union facts e <> None -> Some tag_kind
  | Member { receiver; position; _ } when (match natural facts receiver with Some (Value_kind.Object _) -> true | _ -> false) ->
      site_kind facts Typing_facts.Member_read position ~what:"a field read" ~expected:None
  | Member { receiver; key = "size"; position; _ } when Map_forms.is_collection (natural facts receiver) ->
      site_kind facts Typing_facts.Member_read position ~what:"a size" ~expected:(Some Value_kind.Integer)
  | Member { key = "length"; position; _ } ->
      site_kind facts Typing_facts.Member_read position ~what:"a length" ~expected:(Some Value_kind.Integer)
  | Array_lit (items, position) -> (
      if not facts.is_judged then None
      else
        match Typing_facts.Site_map.find_opt { operation = Array_literal; position } facts.typing.operation_shapes with
        | Some shape -> Value_kind.of_shape shape
        | None -> agreed_items facts items)
  | Index { position; _ } -> site_kind facts Typing_facts.Index_read position ~what:"an item read" ~expected:None
  | Assign { target = To_index { receiver; _ }; operator = Set; _ } -> (
      match natural facts receiver with
      | Some (Value_kind.Array item) -> Value_kind.of_shape item
      | _ -> None)
  | Assign { target = To_member (receiver, key); operator = Set; _ } -> (
      match natural facts receiver with
      | Some (Value_kind.Object fields) -> Option.bind (List.assoc_opt key fields) Value_kind.of_shape
      | _ -> None)
  | Logical ((And | Or), left, right) -> (
      match natural facts left, natural facts right with
      | Some Value_kind.Boolean, Some Value_kind.Boolean -> Some Value_kind.Boolean
      | _ -> None)
  | Logical (Nullish, _, _) -> None
  | Conditional (_, yes, no) -> (
      match arm_kind facts yes, arm_kind facts no with
      | Some a, Some b when Value_kind.equal a b -> Some a
      | Some k, None | None, Some k -> Some k
      | None, None -> None
      | Some (Value_kind.Integer | Value_kind.Number), Some (Value_kind.Integer | Value_kind.Number) -> Some Value_kind.Number
      | Some _, Some _ -> failwith "kava bug: a conditional's arms are a boolean and a number")

  | Call { callee = Name (_, Local { binding; _ }, _); _ } when Program_facts.result_kind facts binding = None -> None
  | Call _ when Map_forms.map_iterator ~kind_of:(natural facts) e <> None -> None
  | Call { position; callee; _ } ->
      let receiver_kind = match callee with Member { receiver; _ } -> natural facts receiver | _ -> None in
      let is_text : bool = receiver_kind = Some Value_kind.Text in
      let is_array : bool = match receiver_kind with Some (Value_kind.Array _) -> true | _ -> false in
      let expected =
        match Global_conversions.called e, callee with
        | Some (String_of _), _ -> Some Value_kind.Text
        | Some (Number_of _), _ -> Some Value_kind.Number
        | None, callee ->
        match callee with
        | Member { receiver = Name ("Math", Global _, _); _ } -> None
        | Name ("toNumber", (Global _ | Undeclared), _) -> Some Value_kind.Number
        | Name (("toI32" | "toI64" | "divTrunc" | "divFloor" | "wrapI32"), (Global _ | Undeclared), _) -> Some Value_kind.Integer
        | Name ("indexOfFrom", (Global _ | Undeclared), _) -> Some Value_kind.Integer
        | Member { key = "slice"; _ } when is_text -> Some Value_kind.Text
        | Member { key = "charCodeAt"; _ } when is_text -> Some Value_kind.Number
        | Member { key = "indexOf"; _ } when is_text -> Some Value_kind.Integer
        | Member { key = "includes"; _ } when is_text -> Some Value_kind.Boolean
        | Member { key = "split"; _ } when is_text -> Some (Value_kind.Array Kava_types.Text)
        | Member { key; _ } when is_text && Text_methods.is_remade key -> Some Value_kind.Text
        | Member { key = "push"; _ } when is_array -> Some Value_kind.Integer
        | Member { key = "join"; _ } when is_array -> Some Value_kind.Text
        | Member { key = "slice"; _ } when is_array -> receiver_kind
        | Member { key = ("unshift" | "lastIndexOf"); _ } when is_array -> Some Value_kind.Integer
        | Name (_, Local { binding; _ }, _) -> Program_facts.result_kind facts binding
        | _ -> None
      in
      site_kind facts Typing_facts.Call position ~what:"a call" ~expected
  | _ -> None

and tag_read_union facts (e : expression) : Kava_types.union option =
  match e with
  | Member { receiver; key = "tag"; _ } -> (
      match natural facts receiver with Some (Value_kind.Object fields) -> Union_facts.record_union fields | _ -> None)
  | _ -> None

and agreed_items facts items =
  let kinds = Long_lists.map (function Single item -> Some (natural facts item) | Spread _ -> None) items in
  let named = List.filter_map (function Some (Some k) -> Some k | _ -> None) kinds in
  if List.mem None kinds then None
  else
    match named with
    | [] -> None
    | first :: rest when List.for_all (fun k -> k = first) rest -> (
        let literals = List.length named < List.length kinds in
        match first with
        | Value_kind.Text when not literals -> Some (Value_kind.Array Kava_types.Text)
        | Value_kind.Boolean when not literals -> Some (Value_kind.Array Kava_types.Boolean)
        | Value_kind.Number -> Some (Value_kind.Array Kava_types.Number)
        | _ -> None)
    | _ -> None

and binary_kind facts operator position ~left ~right left_kind right_kind =
  if operator = Add
     && (Lazy.force left_kind = Some Value_kind.Text || Lazy.force right_kind = Some Value_kind.Text)
  then site_kind facts Typing_facts.Binary_operation position ~what:"a string's `+`" ~expected:(Some Value_kind.Text)
  else if is_bitwise operator then
    match Lazy.force left_kind, Lazy.force right_kind with
    | None, None -> None
    | _ -> operator_kind facts Typing_facts.Binary_operation position ~what:"a bitwise operation" ~expected:(Some Value_kind.Integer) ~own:Value_kind.Integer
  else
    match Lazy.force left_kind, Lazy.force right_kind with
    | None, None -> None
    | _ when operator = Divide ->
        operator_kind facts Typing_facts.Binary_operation position ~what:"a division" ~expected:(Some Value_kind.Number) ~own:Value_kind.Number
    | _ -> (
        match arm_kind_from_natural left left_kind, arm_kind_from_natural right right_kind with
        | Some Value_kind.Number, _ | _, Some Value_kind.Number ->
            operator_kind facts Typing_facts.Binary_operation position ~what:"a binary operation" ~expected:(Some Value_kind.Number) ~own:Value_kind.Number
        | Some k, _ | None, Some k ->
            operator_kind facts Typing_facts.Binary_operation position ~what:"a binary operation" ~expected:(Some k) ~own:(own_arithmetic k)
        | None, None -> None)

and arm_kind facts (e : expression) = arm_kind_from_natural e (lazy (natural facts e))

and arm_kind_from_natural (e : expression) (k : Value_kind.t option Lazy.t) =
  match e with
  | Number (f, _, _) | Unary { operator = Negate | Plus; operand = Number (f, _, _); _ } ->
      if Float.is_integer f then Lazy.force k else Some Value_kind.Number
  | _ -> Lazy.force k

type literal = { kind : Value_kind.t; value : float }

let literal (facts : Program_facts.t) (e : expression) : literal =
  match e with
  | Number (f, _, _) -> (
      match natural facts e with
      | Some Value_kind.Integer when is_safe_whole f -> { kind = Value_kind.Integer; value = f }
      | Some Value_kind.Integer -> { kind = Value_kind.Integer; value = to_int32 f }
      | _ -> { kind = Value_kind.Number; value = f })
  | _ -> invalid_arg "Node_kinds.literal: no number literal"

type compared = Compared of Value_kind.t | Never_equal

let compared_kinds (a : Value_kind.t option) (b : Value_kind.t option) =
  match a, b with
  | None, None -> Compared Value_kind.Number
  | Some k, None | None, Some k -> (
      match k with Value_kind.Number | Value_kind.Integer -> Compared k | _ -> Never_equal)
  | Some x, Some y when Value_kind.equal x y -> Compared x
  | Some (Value_kind.Integer | Value_kind.Number), Some (Value_kind.Integer | Value_kind.Number) -> Compared Value_kind.Number
  | Some _, Some _ -> Never_equal

let tag_compared facts ~operator left right = Union_facts.compared_tag ~operator ~tag_union:(tag_read_union facts) left right

let union_tag_compared facts ~operator left right : bool = tag_compared facts ~operator left right <> None

let compared facts ~operator left right = if union_tag_compared facts ~operator left right then Compared tag_kind else compared_kinds (arm_kind facts left) (arm_kind facts right)
