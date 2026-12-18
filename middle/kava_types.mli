type shape =
  | Number
  | Whole of Kava_integers.integer_type
  | Text
  | Boolean
  | Big
  | Array_of of shape
  | Record of (string * shape) list
  | Instance of string
  | Map_of of shape * shape
  | Set_of of shape
  | Union of union

and union = { name : string; variants : variant list }

and variant = { tag : string; payload : (string * shape) list }

type hold = Shared | Owned | Lent | In_out

val is_value : shape -> bool

val is_key : shape -> bool

val spelling : shape -> string

val tags : union -> string list

val tagged_variant : union -> string -> variant option

val equal : shape -> shape -> bool

val check_text : shape -> string -> string
