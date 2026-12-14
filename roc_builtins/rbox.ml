(* Roc's Box: a value behind one indirection, which lets a type hold itself. *)

type 'a t = Box of 'a [@@unboxed]

let box x = Box x
let unbox (Box x) = x
