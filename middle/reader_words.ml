(* The words the reader knows. Roc oracle: KavaReaderSyntax's word lists. *)

let is_infix_word word : bool = match word with "in" | "of" | "instanceof" -> true | _ -> false
