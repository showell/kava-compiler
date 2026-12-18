open Roc

type emitted = Do of Bytecode.op | Exit of int | Next of int | Short

type t

val empty : t

val of_list : emitted list -> t

val concat : t -> t -> t

val append : t -> emitted -> t

val len : t -> int

val is_empty : t -> bool

val first_items : t -> int -> emitted list

val resolved_breakable : t -> offset:int -> exit:int -> next:int option -> target:int -> t

val resolved_chain : t -> t

val finished : t -> Bytecode.op Rlist.t
