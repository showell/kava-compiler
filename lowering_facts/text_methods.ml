(* The string methods whose answer is a new string: trim, toUpperCase,
   toLowerCase, repeat, padEnd and replaceAll (split's answer is a new
   string[], not a string). A fact of kava's builtins, the same for every
   backend, and its one home: Node_kinds gives such a call the Text kind,
   and Escapes counts it a site that allocates. wasm's
   String_methods.routine_of_key routes these keys and split to its
   routines; test/test_wasm_lowering.ml holds the two lists to each other. *)

let is_remade key : bool =
  match key with
  | "trim" | "toUpperCase" | "toLowerCase" | "repeat" | "padEnd" | "replaceAll" -> true
  | _ -> false
