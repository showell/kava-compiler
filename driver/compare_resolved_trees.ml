(* Hand-written, not generated. Gate 3 for the resolved trees
   (oracle_compare.ml): AstLines.resolved_lines_of (Program.resolved_lines_of), as kava's tree mode
   prints, against `<input>.tree`. *)

let () = Oracle_compare.main ~what:"resolved trees" ~suffix:".tree" ~print:Program.resolved_lines_of
