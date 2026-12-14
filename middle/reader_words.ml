(* The words the reader knows. Roc oracle: KavaReaderSyntax's word lists. *)

let is_infix_word word : bool = match word with "in" | "of" | "instanceof" -> true | _ -> false
let is_keyword word : bool =
  match word with
  | "break" | "case" | "catch" | "class" | "const" | "continue" | "debugger" | "default" | "delete" | "do" | "else" | "export"
  | "extends" | "false" | "finally" | "for" | "function" | "if" | "import" | "in" | "instanceof" | "let" | "new" | "null" | "of"
  | "return" | "static" | "super" | "switch" | "this" | "throw" | "true" | "try" | "typeof" | "var" | "void" | "while" | "with"
  | "yield" ->
    true
  | _ -> false
