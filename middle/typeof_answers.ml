let answers = [ "bigint"; "boolean"; "function"; "number"; "object"; "string"; "undefined" ]

let is_answer (text : string) : bool = List.mem text answers

let missed ~(operator : Operators.binary_operator) (left : Ast.expression) (right : Ast.expression) : string option =
  let written (code : Ast.expression) : string option =
    match code with Text text | Template ([ text ], [], _) -> Some text | _ -> None
  in
  match (operator, left, right) with
  | (Strict_equal | Strict_not_equal), Unary { operator = Type_of; _ }, other
  | (Strict_equal | Strict_not_equal), other, Unary { operator = Type_of; _ } -> (
    match written other with Some text when not (is_answer text) -> Some text | _ -> None)
  | _ -> None
