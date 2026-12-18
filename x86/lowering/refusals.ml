(* What the x86 lowering doesn't compile yet, refused by name ("not
   compiled yet"), with the node's place where one is kept: the one home of
   the refusal and of how a form is named (Walk raises it, Program_executable
   reports it). *)

open Ast
open Ast_places

type refusal = { what : string; position : Lexer.source_position option }

exception Refused of refusal

let refuse what position = raise (Refused { what; position })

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
