(* The parse with Resolve: kava's `tree` mode. The parser layer (compiler/)
   is cut over and Resolve is still generated (generated/resolve.ml), which
   compiler/ can't call (the generated library depends on it), so the two
   meet here, as Parser.program_of and AstLines.resolved_lines_of meet them
   in the Roc. *)

open Roc

(* Parser.program_of: the program parsed, its slots then placed. *)
let program_of (text : Rstr.t) (library : Ast.library) : (Ast.program, Lexer.fault) result =
  Result.map (fun unresolved -> Resolve.program unresolved library) (Parser.unresolved_program_of text)

(* AstLines.resolved_lines_of: the resolved tree's oracle text. *)
let resolved_lines_of (text : Rstr.t) : Rstr.t = Ast_lines.lines_of (program_of text Ast.Core)
