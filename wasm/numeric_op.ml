(* The instructions with no immediate that compute on values: tests,
   comparisons, arithmetic, bits and conversions, as the specification's
   5.4.7 names them. Encode holds each one's opcode.

   The truncations from f64 to an integer come two ways: I32_trunc_f64_s
   and its kin trap on NaN and on a double out of the integer's range; the
   _sat_ forms (WebAssembly 2.0's non-trapping conversions) saturate
   instead, NaN to 0. *)

type t =
  (* i32 tests and comparisons. *)
  | I32_eqz | I32_eq | I32_ne
  | I32_lt_s | I32_lt_u | I32_gt_s | I32_gt_u
  | I32_le_s | I32_le_u | I32_ge_s | I32_ge_u
  (* i64 tests and comparisons. *)
  | I64_eqz | I64_eq | I64_ne
  | I64_lt_s | I64_lt_u | I64_gt_s | I64_gt_u
  | I64_le_s | I64_le_u | I64_ge_s | I64_ge_u
  (* f64 comparisons. *)
  | F64_eq | F64_ne | F64_lt | F64_gt | F64_le | F64_ge
  (* i32 arithmetic and bits. *)
  | I32_clz | I32_ctz | I32_popcnt
  | I32_add | I32_sub | I32_mul | I32_div_s | I32_div_u | I32_rem_s | I32_rem_u
  | I32_and | I32_or | I32_xor | I32_shl | I32_shr_s | I32_shr_u | I32_rotl | I32_rotr
  (* i64 arithmetic and bits. *)
  | I64_clz | I64_ctz | I64_popcnt
  | I64_add | I64_sub | I64_mul | I64_div_s | I64_div_u | I64_rem_s | I64_rem_u
  | I64_and | I64_or | I64_xor | I64_shl | I64_shr_s | I64_shr_u | I64_rotl | I64_rotr
  (* f64 arithmetic; f64 has no remainder. *)
  | F64_abs | F64_neg | F64_ceil | F64_floor | F64_trunc | F64_nearest | F64_sqrt
  | F64_add | F64_sub | F64_mul | F64_div | F64_min | F64_max | F64_copysign
  (* Conversions between i32, i64 and f64. *)
  | I32_wrap_i64
  | I32_trunc_f64_s | I32_trunc_f64_u
  | I64_extend_i32_s | I64_extend_i32_u
  | I64_trunc_f64_s | I64_trunc_f64_u
  | F64_convert_i32_s | F64_convert_i32_u | F64_convert_i64_s | F64_convert_i64_u
  | I64_reinterpret_f64 | F64_reinterpret_i64
  (* f64 to f32 and back, rounding to nearest, ties to even (JavaScript's
     Math.fround is the two in turn). *)
  | F32_demote_f64 | F64_promote_f32
  (* The saturating truncations. *)
  | I32_trunc_sat_f64_s | I32_trunc_sat_f64_u | I64_trunc_sat_f64_s | I64_trunc_sat_f64_u
