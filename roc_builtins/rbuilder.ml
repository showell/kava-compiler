(* A Str built up by appending: what the transpiler writes for a string
   accumulator that is only ever appended to and read at the end
   (the deleted transpiler's string_builders.ml, in git history at f490236). It is not a Roc builtin; docs/builtins.md
   lists it among the support types the transpiler adds.

   It is a value, as a Roc Str is: [append] gives a new builder and leaves
   the old one reading as it did. Roc appends in place to a Str it holds
   uniquely, and so does this, for the newest version of a builder: every
   version shares one Buffer, and a version is a length of it. Appending to
   the newest version adds to the Buffer in place, so a builder used
   linearly costs O(the text) in all. Appending to an older version first
   copies its bytes into a Buffer of its own, so a branch costs one copy,
   never a wrong answer. The bytes below a version's length are never
   changed, so every version reads its own text. *)

(* [no_comparison] is a function, first, so polymorphic =, <> and compare
   raise Invalid_argument at once instead of comparing buffers (the .mli
   forbids them). *)
type t = { no_comparison : unit -> unit; buffer : Buffer.t; length : int } [@@warning "-69"]

(* A closure of its own for each builder (it captures [length]), since
   compare passes over two that are the same closure. *)
let no_comparison length () = ignore length

let fresh text =
  let buffer = Buffer.create (max 64 (2 * String.length text)) in
  Buffer.add_string buffer text;
  buffer

let of_string (text : Rstr.t) =
  let length = String.length text in
  { no_comparison = no_comparison length; buffer = fresh text; length }

let append t (text : Rstr.t) =
  let buffer = if Buffer.length t.buffer = t.length then t.buffer else fresh (Buffer.sub t.buffer 0 t.length) in
  Buffer.add_string buffer text;
  let length = t.length + String.length text in
  { no_comparison = no_comparison length; buffer; length }

let contents t : Rstr.t = Buffer.sub t.buffer 0 t.length
