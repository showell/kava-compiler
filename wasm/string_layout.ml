(* A string's layout in linear memory (roc-js-interpreter
   wasm/roc/StringLayout.roc): at its address, 8 bytes of its count of
   bytes, 8 of its count of UTF-16 units, then its UTF-8 bytes; and its
   NaN-boxed bits, the tag 0xFFFA in the top 16 bits and the address in the
   low 48 (x86/roc/Boxing.roc's boxing). *)

let bytes_offset = 0
let units_offset = 8
let text_offset = 16

let string_tag = 0xFFFAL

(* The bits a string's address is or-ed with to box it. *)
let tag_bits = Int64.shift_left string_tag 48

(* A string's boxed bits, from its address. *)
let boxed_bits at = Int64.add tag_bits (Int64.of_int at)
