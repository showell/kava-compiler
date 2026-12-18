open Runtime_instr
open Numeric_op

let sign_bit = Int64.min_int
let hidden_bit = 0x10000000000000L

let dividend = 0
let divisor = 1
let dividend_bits = 2
let divisor_bits = 3
let dividend_exponent = 4
let divisor_exponent = 5
let sign = 6
let difference = 7

let exponent_instructions from into =
  instructions [
    [ local_get from; i64_const 52L; num I64_shr_u; num I32_wrap_i64 ];
    [ i32_const 0x7FF; num I32_and; local_set into ];
  ]

let normalized_instructions bits exponent =
  let subnormal = instructions [
    [ local_get bits; i64_const 12L; num I64_shl; local_set difference ];
    [ block; loop; local_get difference; i64_const 0L; num I64_lt_s; Wasm_instr.Br_if 1 ];
    [ local_get exponent; i32_const 1; num I32_sub; local_set exponent ];
    [ local_get difference; i64_const 1L; num I64_shl; local_set difference;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get bits; i32_const 1; local_get exponent; num I32_sub; num I64_extend_i32_u ];
    [ num I64_shl; local_set bits ];
  ] in
  let normal = instructions [
    [ local_get bits; i64_const (Int64.sub hidden_bit 1L); num I64_and ];
    [ i64_const hidden_bit; num I64_or; local_set bits ];
  ] in
  instructions [
    [ local_get exponent; num I32_eqz; if_ ]; subnormal; [ Wasm_instr.Else ]; normal;
    [ Wasm_instr.End ];
  ]

let zero_returned_instructions =
  [ f64_const 0.0; local_get dividend; num F64_mul; Wasm_instr.Return ]

let taken_instructions =
  instructions [
    [ local_get dividend_bits; local_get divisor_bits; num I64_sub; local_tee difference ];
    [ i64_const 0L; num I64_ge_s; if_; local_get difference; num I64_eqz; if_ ];
    zero_returned_instructions;
    [ Wasm_instr.End; local_get difference; local_set dividend_bits; Wasm_instr.End ];
  ]

let answered_instructions =
  let product = [ local_get dividend; local_get divisor; num F64_mul ] in
  let nan_answered = instructions [
    [ local_get divisor_bits; i64_const 1L; num I64_shl; num I64_eqz ];
    [ local_get divisor; local_get divisor; num F64_ne; num I32_or ];
    [ local_get dividend_exponent; i32_const 0x7FF; num I32_eq; num I32_or; if_ ];
    product; product;
    [ num F64_div; Wasm_instr.Return; Wasm_instr.End ];
  ] in
  let doubled = instructions [
    [ local_get dividend_bits; i64_const 1L; num I64_shl ];
    [ local_get divisor_bits; i64_const 1L; num I64_shl ];
  ] in
  let small_dividend_answered = instructions [
    doubled;
    [ num I64_le_u; if_ ];
    doubled;
    [ num I64_eq; if_ ];
    zero_returned_instructions;
    [ Wasm_instr.End; local_get dividend; Wasm_instr.Return; Wasm_instr.End ];
  ] in
  instructions [ nan_answered; small_dividend_answered ]

let remainder_instructions =
  let split = instructions [
    [ local_get dividend; num I64_reinterpret_f64; local_set dividend_bits ];
    [ local_get divisor; num I64_reinterpret_f64; local_set divisor_bits ];
    exponent_instructions dividend_bits dividend_exponent;
    exponent_instructions divisor_bits divisor_exponent;
    [ local_get dividend_bits; i64_const sign_bit; num I64_and; local_set sign ];
  ] in
  let stepped = instructions [
    [ block; loop; local_get dividend_exponent; local_get divisor_exponent ];
    [ num I32_le_s; Wasm_instr.Br_if 1 ];
    taken_instructions;
    [ local_get dividend_bits; i64_const 1L; num I64_shl; local_set dividend_bits ];
    [ local_get dividend_exponent; i32_const 1; num I32_sub; local_set dividend_exponent ];
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    taken_instructions;
  ] in
  let raised = instructions [
    [ block; loop; local_get dividend_bits; i64_const 52L; num I64_shr_u ];
    [ num I64_eqz; num I32_eqz; Wasm_instr.Br_if 1 ];
    [ local_get dividend_bits; i64_const 1L; num I64_shl; local_set dividend_bits ];
    [ local_get dividend_exponent; i32_const 1; num I32_sub; local_set dividend_exponent ];
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ] in
  let scaled = instructions [
    [ local_get dividend_exponent; i32_const 0; num I32_gt_s; if_ ];
    [ local_get dividend_bits; i64_const hidden_bit; num I64_sub ];
    [ local_get dividend_exponent; num I64_extend_i32_u; i64_const 52L; num I64_shl; num I64_or ];
    [ local_set dividend_bits; Wasm_instr.Else; local_get dividend_bits; i32_const 1 ];
    [ local_get dividend_exponent; num I32_sub; num I64_extend_i32_u; num I64_shr_u ];
    [ local_set dividend_bits; Wasm_instr.End ];
  ] in
  instructions [
    split; answered_instructions;
    normalized_instructions dividend_bits dividend_exponent;
    normalized_instructions divisor_bits divisor_exponent;
    stepped; raised; scaled;
    [ local_get dividend_bits; local_get sign; num I64_or; num F64_reinterpret_i64 ];
  ]

let routine : Runtime_routine.t = {
  signature = { parameters = [ F64; F64 ]; results = [ F64 ] };
  locals = [ I64; I64; I32; I32; I64; I64 ];
  body = remainder_instructions;
}
