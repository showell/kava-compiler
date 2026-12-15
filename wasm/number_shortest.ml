(* The shortest digits of a double, Raffaello Giulietti's Schubfach ("The
   Schubfach way to render doubles", 2020; OpenJDK's
   DoubleToDecimal.toDecimal), with JavaScript's two changes (the shorter
   candidate tried from 10 up, nothing scaled, so 5e-324 is `5e-324`):
   NumberText.roc's shortest, rounded_product and high_product, ported line
   for line from roc-js-interpreter's wasm/roc/NumberText.roc and held byte
   for byte by runtime.txt. Exact on every double with fixed-width
   arithmetic: one table of 617 rounded-up 126-bit powers of ten
   (Number_table) and three 64-by-128-bit products; wasm has no 128-bit
   product, so high_product makes the high half of a 64-by-64 product from
   32-bit halves. *)

open Runtime_instr
open Numeric_op

let low_32 = 0xFFFFFFFFL
let low_63 = Int64.max_int

(* The double's significand's hidden bit, 2^52. *)
let hidden_bit = 0x10000000000000L

(* The least binary exponent, a subnormal's. *)
let least_binary_exponent = -1074

(* floor(log10(2^q)) is (q * log10_pow2) >> 41 for |q| up to 1100, and
   floor(log10(3/4 * 2^q)) the same less log10_three_quarters;
   floor(log2(10^k)) is (k * log2_pow10) >> 38 for |k| up to 400: the JDK's
   MathUtils. *)
let log10_pow2 = 661971961083L
let log10_three_quarters = 274743187321L
let log2_pow10 = 913124641741L

(* floor(s / 10) is the high half of s * tenth, for s below 2^63. *)
let tenth = 1844674407370955168L

(* A table entry's two words, high then low (Memory_layout.table_entry_bytes
   apart from the next entry's), and the i32 word the exponent is left in. *)
let load_high_word = load Memory_access.I64_load ~align:3 ~offset:0
let load_low_word = load Memory_access.I64_load ~align:3 ~offset:8
let store_word = store Memory_access.I32_store ~align:2 ~offset:0

(* high_product(left, right): the high 64 bits of left * right, unsigned. *)
let high_product_instructions =
  let left = 0 and right = 1 and a_low = 2 and a_high = 3 and b_low = 4 and b_high = 5 in
  let cross_low = 6 and cross_high = 7 and middle_sum = 8 in
  instructions [
    [ local_get left; i64_const low_32; num I64_and; local_set a_low ];
    [ local_get left; i64_const 32L; num I64_shr_u; local_set a_high ];
    [ local_get right; i64_const low_32; num I64_and; local_set b_low ];
    [ local_get right; i64_const 32L; num I64_shr_u; local_set b_high ];
    [ local_get a_low; local_get b_high; num I64_mul; local_set cross_low ];
    [ local_get a_high; local_get b_low; num I64_mul; local_set cross_high ];
    [ local_get a_low; local_get b_low; num I64_mul; i64_const 32L; num I64_shr_u ];
    [ local_get cross_low; i64_const low_32; num I64_and; num I64_add ];
    [ local_get cross_high; i64_const low_32; num I64_and; num I64_add; local_set middle_sum ];
    [ local_get a_high; local_get b_high; num I64_mul ];
    [ local_get cross_low; i64_const 32L; num I64_shr_u; num I64_add ];
    [ local_get cross_high; i64_const 32L; num I64_shr_u; num I64_add ];
    [ local_get middle_sum; i64_const 32L; num I64_shr_u; num I64_add ];
  ]

(* The JDK's rop: g * bound / 2^127, rounded to odd, of the table's
   g = high 2^63 + low. *)
let rounded_product_instructions ~high_product =
  let high = 0 and low = 1 and bound = 2 and low_product = 3 and cross = 4 in
  let high_half = 5 and sum = 6 in
  instructions [
    [ local_get low; local_get bound; call high_product; local_set low_product ];
    [ local_get high; local_get bound; num I64_mul; local_set cross ];
    [ local_get high; local_get bound; call high_product; local_set high_half ];
    [ local_get cross; i64_const 1L; num I64_shr_u; local_get low_product; num I64_add; local_set sum ];
    [ local_get high_half; local_get sum; i64_const 63L; num I64_shr_u; num I64_add ];
    [ local_get sum; i64_const low_63; num I64_and; i64_const low_63; num I64_add ];
    [ i64_const 63L; num I64_shr_u; num I64_or ];
  ]

(* The locals of shortest, past its parameters binary_exponent (0) and
   significand (1). *)
let binary_exponent = 0
let significand = 1
let odd = 2
let middle = 3
let lower = 4
let upper = 5
let decimal_exponent = 6
let shift = 7
let table_high = 8
let table_low = 9
let scaled_middle = 10
let scaled_lower = 11
let scaled_upper = 12
let digits = 13
let shorter_below = 14
let shorter_above = 15
let digits_above = 16
let below_inside = 17
let above_inside = 18
let entry_address = 19
let distance = 20

(* A bound scaled by the table's entry into [into]. *)
let scaled_instructions ~rounded_product ~bound ~into =
  [ local_get table_high; local_get table_low; local_get bound; local_get shift;
    num I64_extend_i32_u; num I64_shl; call rounded_product; local_set into ]

(* Whether the candidates in [below] and [above] lie in the rounding
   interval, into below_inside and above_inside. *)
let tested_instructions below above =
  instructions [
    [ local_get scaled_lower; local_get odd; num I64_add ];
    [ local_get below; i64_const 2L; num I64_shl; num I64_le_u; local_set below_inside ];
    [ local_get above; i64_const 2L; num I64_shl; local_get odd; num I64_add ];
    [ local_get scaled_upper; num I64_le_u; local_set above_inside ];
  ]

(* The one candidate inside the interval returned, when only one is. *)
let chosen_instructions below above =
  [ local_get below_inside; local_get above_inside; num I32_ne; if_;
    local_get below; local_get above; local_get below_inside; Wasm_instr.Select;
    Wasm_instr.Return; Wasm_instr.End ]

(* The decimal exponent from the binary one: floor(log10(2^q)), or
   floor(log10(3/4 2^q)) when the significand is the hidden bit alone and
   the interval below is half as wide. *)
let decimal_exponent_instructions =
  instructions [
    [ local_get significand; i64_const hidden_bit; num I64_ne ];
    [ local_get binary_exponent; i32_const least_binary_exponent; num I32_eq; num I32_or; if_ ];
    [ local_get middle; i64_const 2L; num I64_sub; local_set lower ];
    [ local_get binary_exponent; num I64_extend_i32_s; i64_const log10_pow2; num I64_mul ];
    [ i64_const 41L; num I64_shr_s; num I32_wrap_i64; local_set decimal_exponent; Wasm_instr.Else ];
    [ local_get middle; i64_const 1L; num I64_sub; local_set lower ];
    [ local_get binary_exponent; num I64_extend_i32_s; i64_const log10_pow2; num I64_mul ];
    [ i64_const log10_three_quarters; num I64_sub; i64_const 41L; num I64_shr_s ];
    [ num I32_wrap_i64; local_set decimal_exponent; Wasm_instr.End ];
  ]

(* The JDK's toDecimal(q, c, 0): the decimal digits of significand *
   2^binary_exponent, an integer, their exponent stored at [exponent]. *)
let shortest_instructions ~high_product ~rounded_product ~exponent ~table =
  let starts = instructions [
    [ local_get significand; i64_const 1L; num I64_and; local_set odd ];
    [ local_get significand; i64_const 2L; num I64_shl; local_tee middle ];
    [ i64_const 2L; num I64_add; local_set upper ];
    decimal_exponent_instructions;
  ] in
  let shifts = instructions [
    [ local_get binary_exponent; i32_const 0; local_get decimal_exponent; num I32_sub ];
    [ num I64_extend_i32_s; i64_const log2_pow10; num I64_mul; i64_const 38L; num I64_shr_s ];
    [ num I32_wrap_i64; num I32_add; i32_const 2; num I32_add; local_set shift ];
  ] in
  let entries = instructions [
    [ i32_const table ];
    [ local_get decimal_exponent; i32_const (- Number_table.first_exponent); num I32_add;
      i32_const Memory_layout.table_entry_bytes; num I32_mul ];
    [ num I32_add; local_tee entry_address; load_high_word; local_set table_high ];
    [ local_get entry_address; load_low_word; local_set table_low ];
  ] in
  let scaled = instructions [
    scaled_instructions ~rounded_product ~bound:middle ~into:scaled_middle;
    scaled_instructions ~rounded_product ~bound:lower ~into:scaled_lower;
    scaled_instructions ~rounded_product ~bound:upper ~into:scaled_upper;
  ] in
  let split = instructions [
    [ local_get scaled_middle; i64_const 2L; num I64_shr_u; local_set digits ];
    [ i32_const exponent ];
    [ local_get decimal_exponent; store_word ];
  ] in
  let shorter = instructions [
    [ local_get digits; i64_const 10L; num I64_ge_u; if_; i64_const 10L ];
    [ local_get digits; i64_const tenth; call high_product; num I64_mul ];
    [ local_tee shorter_below; i64_const 10L; num I64_add; local_set shorter_above ];
    tested_instructions shorter_below shorter_above;
    chosen_instructions shorter_below shorter_above;
    [ Wasm_instr.End ];
  ] in
  let same_length = instructions [
    [ local_get digits; i64_const 1L; num I64_add; local_set digits_above ];
    tested_instructions digits digits_above;
    chosen_instructions digits digits_above;
  ] in
  (* Both lie in it: the closer, and the even one on a tie. *)
  let closer = instructions [
    [ local_get scaled_middle; local_get digits; local_get digits_above; num I64_add ];
    [ i64_const 1L; num I64_shl; num I64_sub; local_set distance ];
    [ local_get digits; local_get digits_above ];
    [ local_get distance; i64_const 0L; num I64_lt_s; local_get distance; num I64_eqz ];
    [ local_get digits; i64_const 1L; num I64_and; num I64_eqz; num I32_and; num I32_or;
      Wasm_instr.Select ];
  ] in
  instructions [ starts; shifts; entries; scaled; split; shorter; same_length; closer ]

let i64s n = List.init n (fun _ -> Value_type.I64)

(* The three routines' locals past their parameters and bodies. *)
let high_product : Runtime_routine.t = {
  signature = { parameters = [ I64; I64 ]; results = [ I64 ] };
  locals = i64s 7;
  body = high_product_instructions;
}

let rounded_product ~high_product : Runtime_routine.t = {
  signature = { parameters = [ I64; I64; I64 ]; results = [ I64 ] };
  locals = i64s 4;
  body = rounded_product_instructions ~high_product;
}

let shortest ~high_product ~rounded_product ~exponent ~table : Runtime_routine.t = {
  signature = { parameters = [ I32; I64 ]; results = [ I64 ] };
  locals =
    Runtime_routine.locals_by_index ~parameters:2
      [ (odd, I64); (middle, I64); (lower, I64); (upper, I64); (decimal_exponent, I32);
        (shift, I32); (table_high, I64); (table_low, I64); (scaled_middle, I64);
        (scaled_lower, I64); (scaled_upper, I64); (digits, I64); (shorter_below, I64);
        (shorter_above, I64); (digits_above, I64); (below_inside, I32); (above_inside, I32);
        (entry_address, I32); (distance, I64) ];
  body = shortest_instructions ~high_product ~rounded_product ~exponent ~table;
}
