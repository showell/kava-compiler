open Runtime_instr
open Numeric_op

let store_byte = store Memory_access.I32_store8 ~align:0 ~offset:0
let load_word = load Memory_access.I32_load ~align:2 ~offset:0

let low_63 = Int64.max_int
let hidden_bit = Number_shortest.hidden_bit

let infinity_bits = 0x7FF0000000000000L
let negative_infinity_bits = 0xFFF0000000000000L

let integer_digits_most = 21
let point_least = -6

let exponent_bias_and_bits = 1075
let significand_bits = 52

let char_code c = Char.code c

let put_byte_instructions position byte =
  [ local_get position; i32_const (char_code byte); store_byte;
    local_get position; i32_const 1; num I32_add; local_set position ]

let put_digit_instructions position digit_instructions =
  instructions [
    [ local_get position ];
    digit_instructions;
    [ i32_const (char_code '0'); num I32_add; store_byte ];
    [ local_get position; i32_const 1; num I32_add; local_set position ];
  ]

let put_copy_instructions ~position ~source_instructions ~count_instructions =
  instructions [
    [ local_get position ];
    source_instructions;
    count_instructions;
    [ Wasm_instr.Memory_copy; local_get position ];
    count_instructions;
    [ num I32_add; local_set position ];
  ]

let put_zeros_instructions ~position ~left count_instructions =
  instructions [
    count_instructions;
    [ local_set left; block; loop ];
    [ local_get left; i32_const 0; num I32_le_s; Wasm_instr.Br_if 1 ];
    put_byte_instructions position '0';
    [ local_get left; i32_const 1; num I32_sub; local_set left; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End ];
  ]

let layout_position = 3
let first_digit = 4
let digit_count = 5
let point = 6
let zeros_left = 7
let shown_exponent = 8

let layout_digits_instructions ~digits_end =
  let layout_digits = 0 and exponent = 1 and start = 2 in
  let trimmed = instructions [
    [ block; loop; local_get layout_digits; i64_const 10L; num I64_rem_u ];
    [ num I64_eqz; num I32_eqz; Wasm_instr.Br_if 1 ];
    [ local_get layout_digits; i64_const 10L; num I64_div_u; local_set layout_digits ];
    [ local_get exponent; i32_const 1; num I32_add; local_set exponent; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End ];
  ] in
  let written = instructions [
    [ i32_const digits_end ];
    [ local_set first_digit; loop ];
    [ local_get first_digit; i32_const 1; num I32_sub; local_tee first_digit ];
    [ local_get layout_digits; i64_const 10L; num I64_rem_u; num I32_wrap_i64 ];
    [ i32_const (char_code '0'); num I32_add; store_byte ];
    [ local_get layout_digits; i64_const 10L; num I64_div_u; local_tee layout_digits ];
    [ local_get digit_count; i32_const 1; num I32_add; local_set digit_count ];
    [ i64_const 0L; num I64_ne; Wasm_instr.Br_if 0; Wasm_instr.End ];
  ] in
  instructions [
    trimmed;
    written;
    [ local_get exponent; local_get digit_count; num I32_add; local_set point ];
    [ local_get start; local_set layout_position ];
  ]

let exponent_form_instructions =
  let position = layout_position in
  let rest = instructions [
    put_byte_instructions position '.';
    put_copy_instructions ~position
      ~source_instructions:[ local_get first_digit; i32_const 1; num I32_add ]
      ~count_instructions:[ local_get digit_count; i32_const 1; num I32_sub ];
  ] in
  let signed = instructions [
    put_byte_instructions position 'e';
    [ local_get point; i32_const 1; num I32_sub; local_tee shown_exponent ];
    [ i32_const 0; num I32_lt_s; if_ ];
    put_byte_instructions position '-';
    [ i32_const 0; local_get shown_exponent; num I32_sub; local_set shown_exponent; Wasm_instr.Else ];
    put_byte_instructions position '+';
    [ Wasm_instr.End ];
  ] in
  let hundreds = instructions [
    [ local_get shown_exponent; i32_const 100; num I32_ge_s; if_ ];
    put_digit_instructions position [ local_get shown_exponent; i32_const 100; num I32_div_u ];
    [ Wasm_instr.End ];
  ] in
  let tens = instructions [
    [ local_get shown_exponent; i32_const 10; num I32_ge_s; if_ ];
    put_digit_instructions position
      [ local_get shown_exponent; i32_const 10; num I32_div_u; i32_const 10; num I32_rem_u ];
    [ Wasm_instr.End ];
  ] in
  instructions [
    put_copy_instructions ~position ~source_instructions:[ local_get first_digit ]
      ~count_instructions:[ i32_const 1 ];
    [ local_get digit_count; i32_const 1; num I32_gt_s; if_ ];
    rest;
    [ Wasm_instr.End ];
    signed;
    hundreds;
    tens;
    put_digit_instructions position [ local_get shown_exponent; i32_const 10; num I32_rem_u ];
  ]

let layout_instructions ~digits_end =
  let position = layout_position and start = 2 in
  let zeros = put_zeros_instructions ~position ~left:zeros_left in
  let integer = instructions [
    [ local_get digit_count; local_get point; num I32_le_s ];
    [ local_get point; i32_const integer_digits_most; num I32_le_s; num I32_and; if_ ];
    put_copy_instructions ~position ~source_instructions:[ local_get first_digit ]
      ~count_instructions:[ local_get digit_count ];
    zeros [ local_get point; local_get digit_count; num I32_sub ];
    [ Wasm_instr.Else ];
  ] in
  let pointed = instructions [
    [ local_get point; i32_const 0; num I32_gt_s ];
    [ local_get point; i32_const integer_digits_most; num I32_le_s; num I32_and; if_ ];
    put_copy_instructions ~position ~source_instructions:[ local_get first_digit ]
      ~count_instructions:[ local_get point ];
    put_byte_instructions position '.';
    put_copy_instructions ~position
      ~source_instructions:[ local_get first_digit; local_get point; num I32_add ]
      ~count_instructions:[ local_get digit_count; local_get point; num I32_sub ];
    [ Wasm_instr.Else ];
  ] in
  let small = instructions [
    [ local_get point; i32_const point_least; num I32_gt_s ];
    [ local_get point; i32_const 0; num I32_le_s; num I32_and; if_ ];
    put_byte_instructions position '0';
    put_byte_instructions position '.';
    zeros [ i32_const 0; local_get point; num I32_sub ];
    put_copy_instructions ~position ~source_instructions:[ local_get first_digit ]
      ~count_instructions:[ local_get digit_count ];
    [ Wasm_instr.Else ];
  ] in
  instructions [
    layout_digits_instructions ~digits_end;
    integer;
    pointed;
    small;
    exponent_form_instructions;
    [ Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
    [ local_get position; local_get start; num I32_sub ];
  ]

let number = 0
let start = 1

let special_instructions ~texts ~offset ~count =
  [ if_; local_get start; i32_const (texts + offset); i32_const count; Wasm_instr.Memory_copy;
    i32_const count; Wasm_instr.Return; Wasm_instr.End ]

let bits = 2
let text_position = 3
let fraction = 4
let biased = 5
let right_shift = 6
let text_significand = 7
let text_digits = 8
let text_exponent = 9

let shortest_called_instructions ~shortest ~exponent =
  [ call shortest; local_set text_digits; i32_const exponent; load_word; local_set text_exponent ]

let normal_digits_instructions ~shortest ~exponent =
  instructions [
    [ i32_const exponent_bias_and_bits; local_get biased; num I32_sub; local_set right_shift ];
    [ local_get fraction; i64_const hidden_bit; num I64_or; local_set text_significand ];
    [ local_get text_significand; local_get right_shift; num I64_extend_i32_u; num I64_shr_u ];
    [ local_set text_digits; local_get right_shift; i32_const 0; num I32_gt_s ];
    [ local_get right_shift; i32_const (significand_bits + 1); num I32_lt_s; num I32_and ];
    [ local_get text_digits; local_get right_shift; num I64_extend_i32_u; num I64_shl ];
    [ local_get text_significand; num I64_eq; num I32_and; if_ ];
    [ i32_const 0; local_set text_exponent; Wasm_instr.Else ];
    [ i32_const 0; local_get right_shift; num I32_sub; local_get text_significand ];
    shortest_called_instructions ~shortest ~exponent;
    [ Wasm_instr.End ];
  ]

let nan_text = (0, 3)
let infinity_text = (4, 8)
let negative_infinity_text = (3, 9)
let zero_text = (13, 1)

let number_text_instructions ~shortest ~layout ~exponent ~texts =
  let x = number in
  let special (offset, count) = special_instructions ~texts ~offset ~count in
  let specials = instructions [
    [ local_get x; local_get x; num F64_ne ];
    special nan_text;
    [ local_get x; num I64_reinterpret_f64; i64_const infinity_bits; num I64_eq ];
    special infinity_text;
    [ local_get x; num I64_reinterpret_f64; i64_const negative_infinity_bits; num I64_eq ];
    special negative_infinity_text;
    [ local_get x; f64_const 0.0; num F64_eq ];
    special zero_text;
  ] in
  let signed = instructions [
    [ local_get start; local_set text_position; local_get x; f64_const 0.0; num F64_lt; if_ ];
    put_byte_instructions text_position '-';
    [ Wasm_instr.End ];
  ] in
  let split = instructions [
    [ local_get x; num I64_reinterpret_f64; i64_const low_63; num I64_and; local_tee bits ];
    [ i64_const (Int64.sub hidden_bit 1L); num I64_and; local_set fraction ];
    [ local_get bits; i64_const (Int64.of_int significand_bits); num I64_shr_u; num I32_wrap_i64;
      local_set biased ];
  ] in
  let digits_found = instructions [
    [ local_get biased; num I32_eqz; if_; i32_const Number_shortest.least_binary_exponent;
      local_get fraction ];
    shortest_called_instructions ~shortest ~exponent;
    [ Wasm_instr.Else ];
    normal_digits_instructions ~shortest ~exponent;
    [ Wasm_instr.End ];
  ] in
  let laid_out = [ local_get text_position; local_get start; num I32_sub; local_get text_digits;
                   local_get text_exponent; local_get text_position; call layout; num I32_add ] in
  instructions [ specials; signed; split; digits_found; laid_out ]

let number_text ~shortest ~layout ~exponent ~texts : Runtime_routine.t = {
  signature = { parameters = [ F64; I32 ]; results = [ I32 ] };
  locals =
    Runtime_routine.locals_by_index ~parameters:2
      [ (bits, I64); (text_position, I32); (fraction, I64); (biased, I32); (right_shift, I32);
        (text_significand, I64); (text_digits, I64); (text_exponent, I32) ];
  body = number_text_instructions ~shortest ~layout ~exponent ~texts;
}

let layout ~digits_end : Runtime_routine.t = {
  signature = { parameters = [ I64; I32; I32 ]; results = [ I32 ] };
  locals =
    Runtime_routine.locals_by_index ~parameters:3
      [ (layout_position, I32); (first_digit, I32); (digit_count, I32); (point, I32);
        (zeros_left, I32); (shown_exponent, I32) ];
  body = layout_instructions ~digits_end;
}

let table_bytes =
  let b = Buffer.create Memory_layout.table_bytes_count in
  Array.iter
    (fun (high, low) -> Buffer.add_int64_le b high; Buffer.add_int64_le b low)
    Number_table.entries;
  Buffer.contents b
