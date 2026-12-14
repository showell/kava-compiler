(* SCAFFOLDING: deleted with roc_shaped.ml and port/module_names.txt, when
   the middle layers cut over to the hand Ast (docs/MIDDLE.md, "The
   Roc-shaped tree").

   Written by hand: Roc's TokenLines as the generated tree printer over the
   Roc-shaped tree (generated/roc_shaped_ast_lines.ml, the converter's gate)
   calls it (port/module_names.txt reads TokenLines as this module). The
   helpers are the hand printer's own (front_end/ast_lines.ml holds them
   since TokenLines retired), so both printers print texts, numbers and
   faults one way. *)

let escaped_text = Ast_lines.escaped_text
let fault_line = Ast_lines.fault_line
let f64_bits = Ast_lines.f64_bits
let spelling_text = Ast_lines.spelling_text
