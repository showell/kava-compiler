module Label : sig
  type t
end

type t

val create : unit -> t

val add : t -> Wasm_instr.t -> unit

val block : t -> Block_type.t -> Label.t
val loop : t -> Block_type.t -> Label.t
val if_ : t -> Block_type.t -> Label.t

val else_ : t -> Label.t -> unit

val end_ : t -> Label.t -> unit

val br : t -> Label.t -> unit
val br_if : t -> Label.t -> unit

val br_table : t -> Label.t array -> Label.t -> unit

val length : t -> int
val span : t -> start:int -> stop:int -> Wasm_instr.t array
val rewind : t -> int -> unit

val instructions : t -> Wasm_instr.t array
