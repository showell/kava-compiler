let is_remade key : bool =
  match key with
  | "trim" | "toUpperCase" | "toLowerCase" | "repeat" | "padEnd" | "replaceAll" -> true
  | _ -> false
