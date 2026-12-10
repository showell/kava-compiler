(* A Str built up by appending: what the transpiler writes for a string
   accumulator that is only ever appended to and read at the end
   (transpiler/string_builders.ml). It is not a Roc builtin; docs/builtins.md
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

type t = { buffer : Buffer.t; length : int }

let fresh text =
  let buffer = Buffer.create (max 64 (2 * String.length text)) in
  Buffer.add_string buffer text;
  buffer

let of_string (text : Rstr.t) = { buffer = fresh text; length = String.length text }

let append t (text : Rstr.t) =
  let buffer = if Buffer.length t.buffer = t.length then t.buffer else fresh (Buffer.sub t.buffer 0 t.length) in
  Buffer.add_string buffer text;
  { buffer; length = t.length + String.length text }

let contents t : Rstr.t = Buffer.sub t.buffer 0 t.length
