let strip (typed : Kava_program.typed) =
  let owned = typed.ruled.owned in
  let reader = owned.reader in
  let takes = Ownership_edits.take_edits reader.tokens owned.found.takes in
  let edits =
    Long_lists.append
      (Long_lists.map Edits.cut reader.strip_cuts)
      (Long_lists.append
         (Typed_edits.strip_edits reader.tokens typed.proved.traps)
         (Long_lists.append (Typed_edits.own_call_edits reader.tokens owned.own_calls)
            (Long_lists.append (Builtin_spellings.strip_edits ~cuts:reader.strip_cuts reader.tokens) takes)))
  in
  match Edits.text_with reader.text (Expect_edits.erased reader edits) with
  | Error (`Overlapping at) -> invalid_arg (Printf.sprintf "Kava_output.strip: two of kava's edits overlap at byte %d" at)
  | Ok stripped ->
    if takes = [] then stripped
    else if String.ends_with ~suffix:"\n" stripped then stripped ^ Check_texts.take_method
    else stripped ^ "\n" ^ Check_texts.take_method
