(* The parser: JavaScript text to its tree (parser.ml). *)

(* A parsed program: its tree, and beside it the class table
   (docs/MIDDLE_TYPES.md, F8), each class the desugaring replaced. *)
type parsed_program = { tree : Ast.program; classes : Class_desugaring.class_table }

(* The text's tree before its names' slots are resolved, with its class
   table, or the first fault: the lexer's, a class named twice, or the
   parser's, with its position. *)
val parsed_program : string -> (parsed_program, Lexer.fault) result

(* [parsed_program]'s tree alone, for the readers that need no class table. *)
val unresolved_program : string -> (Ast.program, Lexer.fault) result
