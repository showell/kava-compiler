(* The tree printer (ast_lines.ml): a parse's oracle text, `kava-tree 1`. *)

(* The format's first line. *)
val header : string

(* The resolved tree, or the parser's fault, after the header. Only
   Resolve makes a resolved_program, so no unresolved slot reaches it. *)
val program_lines : (Resolve.resolved_program, Lexer.fault) result -> string


(* The text's tree as Front_end.resolved_program gives it, with the core library. *)
val resolved_lines : string -> string

(* TokenLines' helpers, which the tree keeps (ast_lines.ml): exposed for
   the generated printer over the Roc-shaped tree, which reads TokenLines as
   roc_shaped/roc_shaped_token_lines.ml. *)
val escaped_text : string -> string
val fault_line : Lexer.fault -> string
val f64_bits : float -> string
val spelling_text : Lexer.spelling -> string
