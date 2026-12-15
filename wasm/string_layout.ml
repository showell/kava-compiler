(* A string's layout in linear memory (roc-js-interpreter
   wasm/roc/StringLayout.roc): at its address, 8 bytes of its count of
   bytes, 8 of its count of UTF-16 units, then its UTF-8 bytes; and its
   NaN-boxed bits, the tag 0xFFFA in the top 16 bits and the address in the
   low 48 (x86/roc/Boxing.roc's boxing), of which a wasm32 address fills
   the low 32, so i32.wrap_i64 unboxes it. *)

let bytes_offset = 0
let units_offset = 8
let text_offset = 16

let string_tag = 0xFFFAL

(* The bits a string's address is or-ed with to box it. *)
let tag_bits = Int64.shift_left string_tag 48

(* A string's boxed bits, from its address. *)
let boxed_bits at = Int64.add tag_bits (Int64.of_int at)

(* UTF-8's lead bytes: below continuation_low a character of 1 byte (one
   unit); a continuation byte below lead_two_bytes; from it a character of
   2 bytes, from lead_three_bytes 3, from lead_four_bytes 4 (2 UTF-16 units,
   past U+FFFF). A 3-byte character from lead_e000 is U+E000 to U+FFFF. *)
let continuation_low = 0x80
(* A byte and-ed with continuation_mask is continuation_low when it is a
   continuation byte. *)
let continuation_mask = 0xC0
let lead_two_bytes = 0xC0
let lead_three_bytes = 0xE0
let lead_e000 = 0xEE
let lead_four_bytes = 0xF0
