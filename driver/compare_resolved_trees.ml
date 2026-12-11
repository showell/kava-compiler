(* Hand-written, not generated. Gate 3 for the resolved trees
   (oracle_compare.ml): Ast_lines.resolved_lines, as kava's tree mode
   prints, against `<input>.tree`. *)

let () = Oracle_compare.main ~what:"resolved trees" ~suffix:".tree" ~print:Ast_lines.resolved_lines
