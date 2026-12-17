(* The lowering's builder of a function body: a growable array of
   Wasm_instr.t and the stack of open blocks, loops and ifs. Opening one
   gives a Label.t; a branch names its label, and Code writes the depth the
   label has at that point, so no lowering counts a depth. A label is good
   in the builder that made it, while its block is open: a label from
   another builder, a branch to a closed label, closing a label
   that isn't the innermost, an else outside its if, or a body taken with a
   block still open is an invalid_arg, a bug in the caller. Every operation
   is O(1) amortized. *)

module Label : sig
  type t
end

type t

val create : unit -> t

(* Any instruction but the structured ones (Block, Loop, If, Else, End)
   and the branches (Br, Br_if, Br_table), which go through the functions
   below; invalid_arg on those. *)
val add : t -> Wasm_instr.t -> unit

val block : t -> Block_type.t -> Label.t
val loop : t -> Block_type.t -> Label.t
val if_ : t -> Block_type.t -> Label.t

(* The else of the innermost open if, [label]. *)
val else_ : t -> Label.t -> unit

(* Closes [label], the innermost open block, loop or if. *)
val end_ : t -> Label.t -> unit

val br : t -> Label.t -> unit
val br_if : t -> Label.t -> unit

(* The label for each index, then the label for an index past them. *)
val br_table : t -> Label.t array -> Label.t -> unit

(* Spans, for a choice made after the code is written (If_conversion):
   the count of instructions so far; the instructions from [start] to
   [stop]; and a rewind to [start], invalid_arg when the dropped span opens
   or closes a block. A span rewound is written again through add. These
   cost the span's length. *)
val length : t -> int
val span : t -> start:int -> stop:int -> Wasm_instr.t array
val rewind : t -> int -> unit

(* The body so far, every block closed; the body's own end is the
   encoder's. *)
val instructions : t -> Wasm_instr.t array
