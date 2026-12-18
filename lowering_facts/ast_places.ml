open Ast

let rec expression_place (e : expression) : Lexer.source_position option =
  match e with
  | Name (_, _, position) | Array_lit (_, position) | Destructure (_, _, position) | New (_, _, position) | Instance_of (_, _, _, position) -> Some position
  | Number (_, _, position) -> Some position
  | Unary { position; _ } | Binary { position; _ } | Assign { position; _ } | Update { position; _ } | Member { position; _ } | Index { position; _ }
  | Call { position; _ } | Optional_member { position; _ } | Optional_index { position; _ } | Optional_call { position; _ } ->
      Some position
  | Template (_, _, position :: _) -> Some position
  | Logical (_, left, _) -> expression_place left
  | Conditional (test, _, _) -> expression_place test
  | Chain inner | Instance (_, inner) -> expression_place inner
  | Text _ | Template (_, _, []) | Boolean _ | Null | Undefined | Object_lit _ | Function _ -> None
