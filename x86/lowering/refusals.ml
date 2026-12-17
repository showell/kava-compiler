(* What the x86 lowering doesn't compile yet, refused by name ("not
   compiled yet"), with the node's place where one is kept: the one home of
   the refusal and of how a form is named (Walk raises it, Program_executable
   reports it). *)

open Ast

type refusal = { what : string; position : Lexer.source_position option }

exception Refused of refusal

let refuse what position = raise (Refused { what; position })

(* Where an expression starts, when its node keeps a place: a refusal's
   place. *)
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

(* A statement's form, as a refusal names it, and its place where one is
   kept. *)
let statement_form (s : statement) : string * Lexer.source_position option =
  match s with
  | Expression e -> ("an expression statement", expression_place e)
  | Declare (Self_name, _) -> ("a function's own name", None)
  | Declare ((Let | Const), declarators) ->
      ("a `let` or `const` declaration", match declarators with (d : declarator) :: _ -> Some d.position | [] -> None)
  | Function_declaration { definition; _ } -> ("a function declaration", Some definition.position)
  | If (test, _, _) -> ("an `if`", expression_place test)
  | While { test; _ } -> ("a `while` or `do` loop", expression_place test)
  | For { test; _ } -> ("a `for` loop", Option.bind test expression_place)
  | For_of { position; _ } -> ("a `for-of` loop", Some position)
  | Block_statement _ -> ("a block", None)
  | Return e -> ("a `return`", expression_place e)
  | Throw (_, position) -> ("a `throw`", Some position)
  | Try _ -> ("a `try`", None)
  | Switch { discriminant; _ } -> ("a `switch`", expression_place discriminant)
  | Break _ -> ("a `break`", None)
  | Continue _ -> ("a `continue`", None)
  | Labelled _ -> ("a labelled statement", None)
  | Empty -> ("an empty statement", None)
