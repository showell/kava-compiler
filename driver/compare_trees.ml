(* Hand-written, not generated. Gate 3 for the unresolved trees
   (oracle_compare.ml): AstLines.unresolved_lines_of, as kava's
   tree-unresolved mode prints, against `<input>.tree-unresolved`. *)

let () = Oracle_compare.main ~what:"trees" ~suffix:".tree-unresolved" ~print:Ast_lines.unresolved_lines_of
