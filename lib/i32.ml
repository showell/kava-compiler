(* Roc's I32, -2^31 to 2^31 - 1, as an OCaml int. Only what the VM's
   value rules call (docs/builtins.md): a U32's bits read as one
   (U32.to_i32_wrap) are shifted and turned into a double. *)

type t = int

(* An arithmetic right shift (the sign fills from the left), its count
   modulo 32 as Roc's `_wrap` shifts take it (Builtin.roc: shr_wrap(-32, 2)
   is -8, shr_wrap(32, 32) is 32). *)
let shr_wrap (a : t) (count : int) = a asr (count land 31)

(* Exact: every I32 is a double. *)
let to_f64 (a : t) = float_of_int a
