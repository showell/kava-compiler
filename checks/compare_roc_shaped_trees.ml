(* Hand-written, not generated. Gate 3 for the converter to the Roc-shaped
   tree (roc_shaped/roc_shaped.ml, scaffolding of kava's middle): the
   generated printer over that tree (generated/roc_shaped_ast_lines.ml,
   Roc's AstLines with Ast read as Roc_shaped_ast and Parser as
   Roc_shaped_parser, port/module_names.txt) prints Parser.program_of's
   tree, the hand front end's converted, against `<input>.tree`
   (oracle_compare.ml), the Roc's own tree. AstLines prints every field and
   every tag the converter makes, so every reshaping is held on the whole
   corpus; but for the Canvas library, which no input reads
   (test/test_roc_shaped.ml holds it). *)

let () = Oracle_compare.main ~what:"Roc-shaped trees" ~suffix:".tree" ~print:Roc_shaped_ast_lines.resolved_lines
