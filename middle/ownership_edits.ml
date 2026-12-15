(* The edits the ownership rules' findings make. Roc oracle:
   KavaOutput.roc:540-571, taken_edits. *)

let take_edit tokens (take : Ownership_facts.take) =
  let dot =
    match Tokens.index_at_offset tokens take.dot.offset with
    | Some index -> index
    | None -> invalid_arg (Printf.sprintf "Ownership_edits: the rules place a `take` at its dot, and no token starts at line %d, column %d" take.dot.line take.dot.column)
  in
  let opened = Tokens.plus dot 2 in
  (match (Tokens.get tokens opened).kind with
   | Punct "(" -> ()
   | _ -> invalid_arg (Printf.sprintf "Ownership_edits: a `take` with no `(` after it at line %d, column %d" take.dot.line take.dot.column));
  let first = match (Tokens.get tokens dot).kind with Punct "?." -> Tokens.next dot | _ -> dot in
  Edits.replacement { start = Tokens.start_offset tokens first; stop = Tokens.end_offset tokens opened } "[$kava_take()]("

let take_edits tokens takes = Long_lists.map (take_edit tokens) takes
