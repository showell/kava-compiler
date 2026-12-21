type growth = Never | Always | At_the_length

type write = { grows : growth; stores_arguments : bool }

let of_method (key : string) : write option =
  match key with
  | "push" | "unshift" | "splice" | "set" | "add" -> Some { grows = Always; stores_arguments = true }
  | "fill" -> Some { grows = Never; stores_arguments = true }
  | "join" | "slice" | "sort" | "last_index_of" | "index_of" | "includes" | "get" | "has" | "delete" -> Some { grows = Never; stores_arguments = false }
  | key when Option.is_some (Builtin_table.text_method_named key) -> Some { grows = Never; stores_arguments = false }
  | _ -> None

let keeps_nothing (key : string) : bool = of_method key = Some { grows = Never; stores_arguments = false }

let item_store : write = { grows = At_the_length; stores_arguments = true }
