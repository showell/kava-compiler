(* The parser: JavaScript text to its tree (parser.ml). *)

(* A parsed program: its tree, and beside it the class table
   (docs/MIDDLE_TYPES.md, F8), each class the desugaring replaced; the byte
   offset of each top-level statement's first token, one for each of
   [tree.statements], in order; and how many functions the parse numbered
   (every function number is below it). *)
type parsed_program = { tree : Ast.program; classes : Class_desugaring.class_table; statement_starts : int list; function_count : int }

(* The text's tree before its names' slots are resolved, with its class
   table, or the first fault: the lexer's, a class named twice, or the
   parser's, with its position. *)
val parsed_program : string -> (parsed_program, Lexer.fault) result

(* [parsed_program]'s tree alone, for the readers that need no class table. *)
val unresolved_program : string -> (Ast.program, Lexer.fault) result
