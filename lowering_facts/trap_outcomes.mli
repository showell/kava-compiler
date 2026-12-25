type outcome = Checked | Kept | Elided

type t

val key : Trap.t -> int * Trap.operation

val of_traps : Trap.t list -> t

val recorded : t -> Trap.t -> outcome -> unit

val kept : t -> Trap.t -> unit

val copy_entered : t -> unit

val copy_left : t -> unit

type counts = { traps : int; checked : int; kept : int; elided : int; trap_outcomes : (Trap.t * outcome option) list }

val counted : t -> counts
