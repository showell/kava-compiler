(* Each lowered expression's kind (the wasm design's 3.3, F4), the one
   home of the rule per node. A name's kind is its binding's shape, found
   by its declaring position (Program_facts); an operation's is typing's
   shape at its site. An arithmetic operator's result is its operands'
   kind and a comparison's a boolean, which is also what typing proves:
   in a judged program the site's shape must agree, and a site typing has
   no shape for is kava's bug (the coverage gate), never a refusal, but an
   operator's, which is JavaScript's own (operator_kind). An
   unjudged program has no tables, so its operations take the rule alone,
   its operators JavaScript's own.
   A number literal's kind, judged or unjudged, is decided here alone
   (literal, below, with its number): a bitwise operand's is an integer;
   else the type typing settled it to, kept at its token
   (Typing_facts.literal_shapes: its place's want or its sibling's type);
   else kava's rule by its place where no want reached it
   (Program_facts.wantless: an index key, a case on an integer, a
   comparator's answer; wantless_kind). An operation of literals alone
   (`2 * 3`) in a typed place has the site typing keeps for it (settle). A
   literal none of these gives a kind, and an operation of such literals,
   has [None] here (a comparison's literal takes the other side's kind),
   and is JavaScript's number as a value. A conditional has no site: its kind is
   its arms' (the design's 3.3, the either rule), a number where one arm
   is a number and the other an integer. *)

open Ast

let kava_bug what (position : Lexer.source_position) =
  failwith (Printf.sprintf "kava bug: %s has no shape typing proved (line %d, column %d)" what position.line position.column)

let is_comparison operator : bool =
  match operator with
  | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal -> true
  | Add | Subtract | Multiply | Divide | Remainder | Power | Bit_and | Bit_or | Bit_exclusive_or | Shift_left
  | Shift_right | Shift_right_unsigned -> false

(* The bitwise operators, the one home of the set: i32s alone (LANGUAGE.md
   2.3), never a trap; `>>>`'s answer an i64. *)
let is_bitwise operator : bool =
  match operator with
  | Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned -> true
  | Add | Subtract | Multiply | Divide | Remainder | Power | Strict_equal | Strict_not_equal | Less | Less_or_equal
  | Greater | Greater_or_equal -> false

(* The kind at [site]. In a judged program, typing's shape there, which
   must agree with the rule's [expected] when the rule knows one (a node
   of bare literals it doesn't); else kava's bug. In an unjudged program,
   the rule's, a number where it knows none. *)
let site_kind (facts : Program_facts.t) operation position ~what ~expected =
  if not facts.is_judged then (match expected with Some k -> Some k | None -> Some Value_kind.Number)
  else
    let site : Typing_facts.site = { operation; position } in
    match Typing_facts.Site_map.find_opt site facts.typing.operation_shapes with
    | None -> kava_bug what position
    | Some shape -> (
        let proved = Value_kind.of_shape shape in
        match expected with
        | Some k when proved <> Some k ->
            failwith (Printf.sprintf "kava bug: typing's %s at line %d, column %d disagrees with its operands' kind"
                        what position.line position.column)
        | _ -> proved)

(* An operator's kind at [site], where untyped code means JavaScript's
   own arithmetic: [own], a number's for arithmetic (an integer operand,
   a builtin's answer, widened exactly), so every answer is node's (`%
   0` NaN, `/`, past 2^53), and an integer's for a bitwise operator,
   whose answer is an i32 in JavaScript too. Untyped code is an unjudged
   program's, or a judged program's operator typing keeps no shape for:
   one over integers no type declares (a builtin's answer, `s.indexOf(t)
   + 1` or `/ 2`, in untyped code), which typing leaves as JavaScript's
   own (Typing_walk.settled: Builtin_arithmetic, Own_bitwise). Since such
   a site is always lowered as JavaScript's own, whether typing left it on
   purpose or by a gap needs no record of typing's: either way the answer
   is node's. A site typing has a shape for takes it (site_kind). *)
let operator_kind (facts : Program_facts.t) operation position ~what ~expected ~(own : Value_kind.t) =
  let is_untyped : bool = (not facts.is_judged) || not (Typing_facts.Site_map.mem { operation; position } facts.typing.operation_shapes) in
  if is_untyped then Some own else site_kind facts operation position ~what ~expected

(* JavaScript's own kind for an arithmetic answer the rule gives as [k]:
   a number for a number or an integer. *)
let own_arithmetic (k : Value_kind.t) : Value_kind.t = match k with Integer -> Number | k -> k

(* A number literal's kind: the type typing settled it to (a want, or its
   sibling's), kept at its token (Typing_facts.literal_shapes); a literal
   nothing settled has none here. *)
let literal_kind (facts : Program_facts.t) position : Value_kind.t option =
  match Typing_facts.Position_map.find_opt position facts.typing.literal_shapes with
  | Some shape -> Value_kind.of_shape shape
  | None -> None

(* JavaScript's ToInt32 of a finite number: its integer part, modulo 2^32,
   read signed. *)
let to_int32 (f : float) : float =
  let m = Float.rem (Float.trunc f) 4294967296.0 in
  let m = if m < 0.0 then m +. 4294967296.0 else m in
  if m >= 2147483648.0 then m -. 4294967296.0 else m

let is_safe_whole (f : float) : bool = Float.is_integer f && Float.abs f <= 9007199254740991.0

(* A union's tag read's kind on the compiled targets: its union record's
   `tag` (Union_facts.tag_shape), a scalar, so a kind always. *)
let tag_kind : Value_kind.t =
  match Value_kind.of_shape Union_facts.tag_shape with Some k -> k | None -> invalid_arg "Node_kinds: a union's tag of no kind"

(* A number literal's kind where typing's walk gave it no want: kava's rule
   by its place (Program_facts.wantless). A bitwise operand is an integer
   whatever its value (the operator takes its ToInt32: literal, below); an
   index key, a case on an integer discriminant or a comparator's answer is
   one only when the literal is a whole number in kava's range, and is
   JavaScript's number otherwise. *)
let rec wantless_kind (facts : Program_facts.t) (f : float) (position : Lexer.source_position) : Value_kind.t option =
  match Hashtbl.find_opt facts.wantless position.offset with
  | Some Bitwise_operand -> Some Value_kind.Integer
  | Some Index_key when is_safe_whole f -> Some Value_kind.Integer
  | Some (Case_of discriminant) when is_safe_whole f -> (
      match natural facts discriminant with Some Value_kind.Integer -> Some Value_kind.Integer | _ -> None)
  | Some (Answer_of binding) when is_safe_whole f -> (
      match Program_facts.result_kind facts binding with Some (Value_kind.Integer | Value_kind.Number as k) -> Some k | _ -> None)
  | Some (Index_key | Case_of _ | Answer_of _) | None -> None

(* A node's kind, found once a node: the memo in facts (keyed by the
   node itself) holds each answer, so a walk asking every node's kind
   costs each node once, not its subtree's size (a chain of n `+`s n^2). *)
and natural (facts : Program_facts.t) (e : expression) : Value_kind.t option =
  match Program_facts.Node_table.find_opt facts.kinds e with
  | Some k -> k
  | None ->
      let k = computed_kind facts e in
      Program_facts.Node_table.replace facts.kinds e k;
      k

(* A node's kind by the rule, its operands' read through natural. *)
and computed_kind (facts : Program_facts.t) (e : expression) : Value_kind.t option =
  match e with
  (* A literal the lowering made (Union_facts' zeros and tags), at no
     token: its spelling's kind. *)
  | Number (_, spelling, { origin = Desugared; _ }) -> Some (match spelling with Lexer.Integer -> Value_kind.Integer | Lexer.Decimal -> Value_kind.Number)
  (* A bitwise operand is an integer by kava's rule, before any sibling's
     type typing settled it to (`1.5 | 0` settles the 0 to a number). *)
  | Number (f, _, position) when Hashtbl.find_opt facts.wantless position.offset = Some Program_facts.Bitwise_operand -> wantless_kind facts f position
  | Number (f, _, position) -> (match literal_kind facts position with Some k -> Some k | None -> wantless_kind facts f position)
  (* A negated literal is a literal (typing keeps its type at the number,
     and no unary site): its kind is the literal's. *)
  | Unary { operator = Negate; operand = Number _ as literal; _ } -> natural facts literal
  | Boolean _ -> Some Value_kind.Boolean
  | Text _ | Template _ -> Some Value_kind.Text
  | Name (("NaN" | "Infinity"), Global _, _) -> Some Value_kind.Number
  | Name (_, Local { binding; _ }, _) -> Program_facts.binding_kind facts binding
  | Unary { operator; operand; position } -> (
      (* `-` of an integer is JavaScript's number (`-0`); `+` keeps its
         value; `~` answers an i32. *)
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
  (* A union's tag is its variant's number on the compiled targets (its
     union record's `tag`, Union_facts.tag_shape), where typing proves the
     string JavaScript holds. *)
  | Member { key = "tag"; _ } when tag_read_union facts e <> None -> Some tag_kind
  | Member { receiver; position; _ } when (match natural facts receiver with Some (Value_kind.Object _) -> true | _ -> false) ->
      site_kind facts Typing_facts.Member_read position ~what:"a field read" ~expected:None
  | Member { receiver; key = "size"; position; _ } when Map_forms.is_collection (natural facts receiver) ->
      site_kind facts Typing_facts.Member_read position ~what:"a size" ~expected:(Some Value_kind.Integer)
  | Member { key = "length"; position; _ } ->
      site_kind facts Typing_facts.Member_read position ~what:"a length" ~expected:(Some Value_kind.Integer)
  (* An array literal's kind is its typed place's, which typing keeps at its
     `[`. One with no typed place is typing's agreed item (`["a", s]`, kava's
     rule for an array written out alone), here only where its items'
     kinds name their type: strings, booleans or numbers, a number literal
     among numbers. Any other has none here (Lower_refusals names it). *)
  | Array_lit (items, position) -> (
      if not facts.is_judged then None
      else
        match Typing_facts.Site_map.find_opt { operation = Array_literal; position } facts.typing.operation_shapes with
        | Some shape -> Value_kind.of_shape shape
        | None -> agreed_items facts items)
  | Index { position; _ } -> site_kind facts Typing_facts.Index_read position ~what:"an item read" ~expected:None
  (* An item stored, as a value: the item's kind, its array's items'. *)
  | Assign { target = To_index { receiver; _ }; operator = Set; _ } -> (
      match natural facts receiver with
      | Some (Value_kind.Array item) -> Value_kind.of_shape item
      | _ -> None)
  (* A field written, as a value: the field's kind. *)
  | Assign { target = To_member (receiver, key); operator = Set; _ } -> (
      match natural facts receiver with
      | Some (Value_kind.Object fields) -> Option.bind (List.assoc_opt key fields) Value_kind.of_shape
      | _ -> None)
  (* JavaScript's `&&` and `||` answer an operand: a boolean exactly when
     both are booleans; any other's kind is none here (each backend refuses
     it by name). `??` likewise (q258, the x86 string review). *)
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
  (* A Map's keys(), values() or entries() is walked in place, never a
     value: typing keeps no shape at it (Map_forms.map_iterator). *)
  | Call _ when Map_forms.map_iterator ~kind_of:(natural facts) e <> None -> None
  | Call { position; callee; _ } ->
      (* A method's answer by its receiver's kind: a string's, an array's;
         any other's is typing's alone (Lower_refusals names it). *)
      let receiver_kind = match callee with Member { receiver; _ } -> natural facts receiver | _ -> None in
      let is_text : bool = receiver_kind = Some Value_kind.Text in
      let is_array : bool = match receiver_kind with Some (Value_kind.Array _) -> true | _ -> false in
      let expected =
        match Global_conversions.called e, callee with
        | Some (String_of _), _ -> Some Value_kind.Text
        | Some (Number_of _), _ -> Some Value_kind.Number
        | None, callee ->
        match callee with
        | Member { receiver = Name ("Math", Global _, _); _ } -> None  (* a number, or an integer of an integer *)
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

(* The union whose tag [e] reads, when it reads one: `u.tag` of a value
   whose kind is a union record. *)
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

(* A binary operation's kind (not a comparison's), each operand's natural
   kind found once: [left_kind] and [right_kind] are lazy, forced where
   the rule first needs them, since asking an operand again at each
   question made a chain of n operators cost 3^n. *)
and binary_kind facts operator position ~left ~right left_kind right_kind =
  if operator = Add
     && (Lazy.force left_kind = Some Value_kind.Text || Lazy.force right_kind = Some Value_kind.Text)
  then site_kind facts Typing_facts.Binary_operation position ~what:"a string's `+`" ~expected:(Some Value_kind.Text)
  else if is_bitwise operator then
    (* A bitwise operation's kind: an integer's, its operands i32s. *)
    match Lazy.force left_kind, Lazy.force right_kind with
    | None, None -> None
    | _ -> operator_kind facts Typing_facts.Binary_operation position ~what:"a bitwise operation" ~expected:(Some Value_kind.Integer) ~own:Value_kind.Integer
  else
    (* An arithmetic operation's kind: its operands', a number where either
       is one (kava widens an i32 beside a number), a fractional literal a
       number (arm_kind: `k + 0.5` is a number's sum). An operation of bare
       literals alone has none: typing keeps it as a literal. *)
    match Lazy.force left_kind, Lazy.force right_kind with
    | None, None -> None
    | _ when operator = Divide ->
        (* `/` answers a number, its integer operands widened (kava refuses
           it where the answer could need an i64's range: divTrunc). *)
        operator_kind facts Typing_facts.Binary_operation position ~what:"a division" ~expected:(Some Value_kind.Number) ~own:Value_kind.Number
    | _ -> (
        match arm_kind_from_natural left left_kind, arm_kind_from_natural right right_kind with
        | Some Value_kind.Number, _ | _, Some Value_kind.Number ->
            operator_kind facts Typing_facts.Binary_operation position ~what:"a binary operation" ~expected:(Some Value_kind.Number) ~own:Value_kind.Number
        | Some k, _ | None, Some k ->
            operator_kind facts Typing_facts.Binary_operation position ~what:"a binary operation" ~expected:(Some k) ~own:(own_arithmetic k)
        | None, None -> None)

(* A conditional's arm's kind: its own, or a number for a fractional
   literal, which no integer holds (`t ? a : 0.5` is a number). *)
and arm_kind facts (e : expression) = arm_kind_from_natural e (lazy (natural facts e))

(* [e]'s arm kind, given its natural kind [k], forced only for a node
   that is no number literal. *)
and arm_kind_from_natural (e : expression) (k : Value_kind.t option Lazy.t) =
  match e with
  | Number (f, _, _) | Unary { operator = Negate | Plus; operand = Number (f, _, _); _ } ->
      if Float.is_integer f then Lazy.force k else Some Value_kind.Number
  | _ -> Lazy.force k

(* A number literal as a value, the one home of its kind and of the number
   written for it, which every backend only reads: typing's settled kind
   (a want or a sibling's type), else kava's rule by its place
   (wantless_kind), else JavaScript's number. An integer's number is the
   literal, but for a bitwise operand past kava's range or not whole
   (`1.5 | 0`, `9007199254740993 | 0`), whose number is its ToInt32, as
   JavaScript computes it; a bitwise operand inside the range is written
   as itself, since the operator takes the low 32 bits (ToInt32) anyway. *)
type literal = { kind : Value_kind.t; value : float }

let literal (facts : Program_facts.t) (e : expression) : literal =
  match e with
  | Number (f, _, _) -> (
      match natural facts e with
      | Some Value_kind.Integer when is_safe_whole f -> { kind = Value_kind.Integer; value = f }
      | Some Value_kind.Integer -> { kind = Value_kind.Integer; value = to_int32 f }
      | _ -> { kind = Value_kind.Number; value = f })
  | _ -> invalid_arg "Node_kinds.literal: no number literal"

(* What a comparison or a switch's case compares at, the one home of the
   rule: the two sides' kinds (a whole literal its own kind where one is
   decided (natural), else the other side's; a fractional one is a
   number's, arm_kind), one kind where they agree, a
   number where one is a number and the other an integer (the integer
   widened, exactly); and where they can never be equal (a string, a
   boolean, an array or an object beside another kind), Never_equal: `===`
   is false, `!==` true, a case never matches. *)
type compared = Compared of Value_kind.t | Never_equal

let compared_kinds (a : Value_kind.t option) (b : Value_kind.t option) =
  match a, b with
  | None, None -> Compared Value_kind.Number
  | Some k, None | None, Some k -> (
      match k with Value_kind.Number | Value_kind.Integer -> Compared k | _ -> Never_equal)
  | Some x, Some y when Value_kind.equal x y -> Compared x
  | Some (Value_kind.Integer | Value_kind.Number), Some (Value_kind.Integer | Value_kind.Number) -> Compared Value_kind.Number
  | Some _, Some _ -> Never_equal

(* The union and written tag a comparison compares as two integers, when
   it compares a union's tag (Union_facts.compared_tag, the rule's one home). *)
let tag_compared facts ~operator left right = Union_facts.compared_tag ~operator ~tag_union:(tag_read_union facts) left right

let union_tag_compared facts ~operator left right : bool = tag_compared facts ~operator left right <> None

let compared facts ~operator left right = if union_tag_compared facts ~operator left right then Compared tag_kind else compared_kinds (arm_kind facts left) (arm_kind facts right)
