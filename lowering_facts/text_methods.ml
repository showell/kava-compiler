let is_remade key : bool =
  match Builtin_table.text_method_named key with
  | Some Slice -> false
  | Some m -> (Builtin_table.text_facts m).answer = Builtin_table.Text_answer
  | None -> false
