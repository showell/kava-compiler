(* A string's layout in linear memory (roc-js-interpreter
   wasm/roc/StringLayout.roc): at its address, 8 bytes of its count of
   bytes, 8 of its count of UTF-16 units, then its UTF-8 bytes; and its
   NaN-boxed bits, the tag 0xFFFA in the top 16 bits and the address in the
   low 48 (x86/roc/Boxing.roc's boxing), of which a wasm32 address fills
   the low 32, so i32.wrap_i64 unboxes it. *)

let bytes_offset = 0
(* The high 32 bits of the count of bytes' word: the string's holders past
   its first (Frees_runtime's counts). Every routine reads the count of
   bytes as the low i32 and writes the word whole, its high half 0, so a
   string is born with one holder. *)
let count_offset = 4
let units_offset = 8
let text_offset = 16

let string_tag = 0xFFFAL

(* The bits a string's address is or-ed with to box it. *)
let tag_bits = Int64.shift_left string_tag 48

(* A string's boxed bits, from its address. *)
let boxed_bits at = Int64.add tag_bits (Int64.of_int at)

(* The UTF-16 units of UTF-8 [text]: one a character, two past U+FFFF (a
   lead byte from 0xF0), as StringLayout.roc's code_units counts them. *)
let code_units text =
  let units = ref 0 in
  String.iter
    (fun c ->
      let byte = Char.code c in
      if byte < 0x80 || byte >= 0xC0 then incr units;
      if byte >= 0xF0 then incr units)
    text;
  !units

(* A string constant's bytes as memory holds it (StringLayout.roc's
   laid_out): its count of bytes, its count of units, its UTF-8 bytes,
   zeros to 8. *)
let laid_out text =
  let b = Buffer.create (text_offset + String.length text + 8) in
  Buffer.add_int64_le b (Int64.of_int (String.length text));
  Buffer.add_int64_le b (Int64.of_int (code_units text));
  Buffer.add_string b text;
  Buffer.add_string b (String.make ((8 - (String.length text mod 8)) mod 8) '\000');
  Buffer.contents b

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
