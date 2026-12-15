(* Each lowered expression's kind (the wasm design's 3.3, F4), the one
   home of the rule per node. A name's kind is its binding's shape, found
   by its declaring position (Program_facts); an operation's is typing's
   shape at its site. An arithmetic operator's result is its operands'
   kind and a comparison's a boolean, which is also what typing proves:
   in a judged program the site's shape must agree, and a site typing has
   no shape for is kava's bug (the coverage gate), never a refusal. An
   unjudged program has no tables, so its operations take the rule alone.
   A bare number literal has no kind of its own: it takes its context's
   ([None] here). *)

open Ast

let kava_bug what (position : Lexer.source_position) =
  failwith (Printf.sprintf "kava bug: %s has no shape typing proved (line %d, column %d)" what position.line position.column)

let is_comparison operator : bool =
  match operator with
  | Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal -> true
  | Add | Subtract | Multiply | Divide | Remainder | Power | Bit_and | Bit_or | Bit_exclusive_or | Shift_left
  | Shift_right | Shift_right_unsigned -> false

(* Typing's shape at [site] as a kind; checked against [expected] when
   typing judged the program. *)
let site_kind (facts : Program_facts.t) operation position ~what ~expected =
  if not facts.is_judged then expected
  else
    let site : Typing_facts.site = { operation; position } in
    match Typing_facts.Site_map.find_opt site facts.typing.operation_shapes with
    | None -> kava_bug what position
    | Some shape -> (
        match Value_kind.of_shape shape with
        | Some kind -> Some kind
        | None -> None)

let rec natural (facts : Program_facts.t) (e : expression) : Value_kind.t option =
  match e with
  | Number _ -> None
  | Boolean _ -> Some Value_kind.Boolean_i32
  | Name (("NaN" | "Infinity"), Global _, _) -> Some Value_kind.F64
  | Name (_, Local { binding; _ }, _) -> Program_facts.binding_kind facts binding
  | Unary { operator = Not; _ } -> Some Value_kind.Boolean_i32
  | Unary { operand; position; _ } ->
      site_kind facts Typing_facts.Unary_operation position ~what:"a unary operation" ~expected:(natural facts operand)
  | Binary { operator; left; right; position; _ } ->
      let expected =
        if is_comparison operator then Some Value_kind.Boolean_i32
        else match natural facts left with Some k -> Some k | None -> natural_or_number facts right
      in
      site_kind facts Typing_facts.Binary_operation position ~what:"a binary operation" ~expected
  | Logical (_, left, right) | Conditional (_, left, right) -> (
      match natural facts left with Some k -> Some k | None -> natural facts right)
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when Program_facts.result_kind facts binding = None -> None
  | Call { position; callee; _ } ->
      let expected =
        match callee with
        | Member { receiver = Name ("Math", Global _, _); _ } -> Some Value_kind.F64
        | Name (_, Local { binding; _ }, _) -> Program_facts.result_kind facts binding
        | _ -> None
      in
      site_kind facts Typing_facts.Call position ~what:"a call" ~expected
  | _ -> None

(* A number literal's operations, left alone, are a number's. *)
and natural_or_number facts e = match natural facts e with Some k -> Some k | None -> Some Value_kind.F64
