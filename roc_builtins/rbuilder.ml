type t = { no_comparison : unit -> unit; buffer : Buffer.t; length : int } [@@warning "-69"]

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
