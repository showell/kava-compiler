(* The words the reader knows, as plain string tests. Roc oracle: the word
   lists of KavaReaderSyntax (kava/roc/KavaReaderSyntax.roc). A word test
   is a string match, which OCaml compiles to compares by length and bytes. *)

(* Whether a word after a name is JavaScript's infix operator, `in`, `of`
   or `instanceof`, so the name before it is no addition's keyword. *)
val is_infix_word : string -> bool
