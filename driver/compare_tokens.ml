(* Hand-written, not generated. Gate 3 for the tokens (oracle_compare.ml):
   TokenLines' lines for each input, against `<input>.tokens`. *)

let () = Oracle_compare.main ~what:"tokens" ~suffix:".tokens" ~print:Token_lines.lines_of
