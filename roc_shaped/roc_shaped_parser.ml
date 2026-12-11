(* SCAFFOLDING: deleted, with roc_shaped.ml, generated/roc_shaped_ast.ml and
   port/module_names.txt, when the middle layers cut over to the hand Ast
   (docs/MIDDLE.md, "The Roc-shaped tree").

   Written by hand: Roc's Parser.program_of as kava's transpiled middle
   calls it (port/module_names.txt reads Parser as this module): the hand
   front end's resolved tree of the text, converted to the Roc-shaped tree
   (roc_shaped.ml). Scaffolding, deleted with the middle's cutover. *)

(* The text's resolved tree in Roc's shape, or the first fault. *)
let program_of (text : Roc.Rstr.t) (library : Roc_shaped_ast.library) : (Roc_shaped_ast.program, Lexer.fault) result =
  Result.map
    (fun (resolved : Resolve.resolved_program) -> Roc_shaped.program resolved.tree)
    (Front_end.resolved_program text (Roc_shaped.hand_library library))
