let bytes_offset = 0
let count_offset = 4
let units_offset = 8
let text_offset = 16

let string_tag = 0xFFFAL

let tag_bits = Int64.shift_left string_tag 48

let boxed_bits at = Int64.add tag_bits (Int64.of_int at)

let code_units text =
  let units = ref 0 in
  String.iter
    (fun c ->
      let byte = Char.code c in
      if byte < 0x80 || byte >= 0xC0 then incr units;
      if byte >= 0xF0 then incr units)
    text;
  !units

let laid_out text =
  let b = Buffer.create (text_offset + String.length text + 8) in
  Buffer.add_int64_le b (Int64.of_int (String.length text));
  Buffer.add_int64_le b (Int64.of_int (code_units text));
  Buffer.add_string b text;
  Buffer.add_string b (String.make ((8 - (String.length text mod 8)) mod 8) '\000');
  Buffer.contents b

let continuation_low = 0x80
let continuation_mask = 0xC0
let lead_two_bytes = 0xC0
let lead_three_bytes = 0xE0
let lead_e000 = 0xEE
let lead_four_bytes = 0xF0
