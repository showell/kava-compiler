type growth = Never | Always | At_the_length

type write = { grows : growth; stores_arguments : bool }

let of_method (key : string) : write option =
  match key with
  | "push" | "unshift" | "splice" | "set" | "add" -> Some { grows = Always; stores_arguments = true }
  | "fill" -> Some { grows = Never; stores_arguments = true }
  | "join" | "slice" | "sort" | "lastIndexOf" | "charCodeAt" | "indexOf" | "includes" | "trim" | "toUpperCase" | "toLowerCase" | "repeat"
  | "padEnd" | "replaceAll" | "split" | "get" | "has" | "delete" ->
      Some { grows = Never; stores_arguments = false }
  | _ -> None

let item_store : write = { grows = At_the_length; stores_arguments = true }
