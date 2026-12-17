(* `typeof`'s answer set as kava defines it, and the one recogniser of a
   comparison of a `typeof` with a written string outside it. The answers
   are those a kava value can give: vm/value_rules.ml's type_of ("number",
   "string", "boolean", "object", "undefined", "function"), and "bigint",
   a typed `bigint`'s, which node answers and the VM holds no value of.
   JavaScript's "symbol" is not one, since no kava value is a symbol. Such a
   comparison is always false (`===`) or always true (`!==`), a
   misspelling, so typed code refuses it (typing_walk.ml's operation). *)

let answers = [ "bigint"; "boolean"; "function"; "number"; "object"; "string"; "undefined" ]

let is_answer (text : string) : bool = List.mem text answers

(* The string a `===` or `!==` compares a `typeof` with, in either
   operand order, when it is written out (a string literal or a template
   with no substitution) and is none of the answers. *)
let missed ~(operator : Ast.binary_operator) (left : Ast.expression) (right : Ast.expression) : string option =
  let written (code : Ast.expression) : string option =
    match code with Text text | Template ([ text ], [], _) -> Some text | _ -> None
  in
  match (operator, left, right) with
  | (Strict_equal | Strict_not_equal), Unary { operator = Type_of; _ }, other
  | (Strict_equal | Strict_not_equal), other, Unary { operator = Type_of; _ } -> (
    match written other with Some text when not (is_answer text) -> Some text | _ -> None)
  | _ -> None
