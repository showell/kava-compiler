open Runtime_instr
open Numeric_op

type uses = { arguments : bool; numbers : bool }

let array_routine = 0
let number_routine = 1
let names = [| "arguments_array"; "number_of_text" |]

let number_text = Stop_texts.number_of_text

let load_word = load Memory_access.I32_load ~align:2 ~offset:0
let load_byte = load Memory_access.I32_load8_u ~align:0 ~offset:0
let store_byte = store Memory_access.I32_store8 ~align:0 ~offset:0

let sizes_bytes = 8
let bytes_word_offset = 4

let array_instructions ~allocate ~new_array ~value_push ~sizes_import ~values_import ~global =
  let count = 0 and bytes = 1 and pointers = 2 and buffer = 3 and place = 4 and at = 5 in
  let length = 6 and units = 7 and made = 8 and array = 9 in
  let checked = [ num I32_eqz; num I32_eqz; if_; Wasm_instr.Unreachable; Wasm_instr.End ] in
  let pushed = instructions [
    [ i32_const 0; local_set length; i32_const 0; local_set units; block; loop; local_get at;
      local_get length; num I32_add; load_byte; local_tee made; num I32_eqz; Wasm_instr.Br_if 1;
      local_get units; local_get made; i32_const String_layout.continuation_low; num I32_lt_u;
      local_get made; i32_const String_layout.lead_two_bytes; num I32_ge_u; num I32_or; num I32_add;
      local_get made; i32_const String_layout.lead_four_bytes; num I32_ge_u; num I32_add;
      local_set units; local_get length; i32_const 1; num I32_add; local_set length;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.block_size_instructions [ local_get length ];
    [ call allocate; local_tee made; local_get length; num I64_extend_i32_u; Strings_runtime.store_length;
      local_get made; local_get units; num I64_extend_i32_u; Strings_runtime.store_units;
      local_get made; Strings_runtime.text_start; num I32_add; local_get at; local_get length;
      Wasm_instr.Memory_copy; local_get array; local_get made; num I64_extend_i32_u;
      i64_const String_layout.tag_bits; num I64_or; call value_push; Wasm_instr.Drop ];
  ] in
  instructions [
    [ global_get global; num I64_eqz; num I32_eqz; if_; global_get global; Wasm_instr.Return;
      Wasm_instr.End;
      i32_const sizes_bytes; call allocate; local_tee pointers; local_get pointers;
      i32_const bytes_word_offset; num I32_add; call sizes_import ];
    checked;
    [ local_get pointers; load_word; local_set count; local_get pointers;
      load Memory_access.I32_load ~align:2 ~offset:bytes_word_offset; local_set bytes;
      local_get count; i32_const 2; num I32_shl; i32_const 8; num I32_add; call allocate;
      local_set pointers; local_get bytes; i32_const 1; num I32_add; call allocate; local_tee buffer;
      local_get bytes; num I32_add; i32_const 0; store_byte; local_get pointers; local_get buffer;
      call values_import ];
    checked;
    [ i32_const 0; i32_const Arrays_runtime.value_shift; i32_const Arrays_runtime.values_code;
      call new_array ];
    [ local_set array; local_get buffer; local_get bytes; num I32_add; local_set at; local_get count;
      if_; local_get pointers; load_word; local_set at; Wasm_instr.End ];
    pushed;
    [ local_get array; local_get made; num I64_extend_i32_u; i64_const String_layout.tag_bits;
      num I64_or; call value_push; Wasm_instr.Drop;
      i32_const 1; local_set place; block; loop; local_get place; local_get count; num I32_ge_u;
      Wasm_instr.Br_if 1; local_get pointers; local_get place; i32_const 2; num I32_shl; num I32_add;
      load_word; local_set at ];
    pushed;
    [ local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End;
      Wasm_instr.End; local_get array; global_set global; local_get array ];
  ]

let whitespace_test_instructions at_byte =
  [ local_get at_byte; i32_const (Char.code ' '); num I32_eq; local_get at_byte;
    i32_const (Char.code '\t'); num I32_sub; i32_const 5; num I32_lt_u; num I32_or ]

let digits_most = 15
let exact_power_most = 22
let exponent_digits_most = 4
let ascii_end = 128
let canonical_nan = 0x7FF8000000000000L

let number_instructions ~trap ~text_at =
  let at = 1 and last = 2 and negative = 3 and read = 4 and mantissa = 5 and significant = 6 and fraction = 7 in
  let scale = 8 and any = 9 and long = 10 and exponent = 11 and exponent_negative = 12 and exponent_digits = 13 in
  let power = 14 and tens = 15 and unsigned_at = 16 and radix_at = 17 and radix_limit = 18 and radix_hex = 19 in
  let message = text_at + String_layout.text_offset in
  let stop =
    [ i32_const message; i32_const (String.length number_text); f64_const 0.0; i32_const 0;
      i32_const 0; i32_const 0; call trap; Wasm_instr.Unreachable ]
  in
  let code c = i32_const (Char.code c) in
  let step l n = [ local_get l; i32_const n; num I32_add; local_set l ] in
  let set l n = [ i32_const n; local_set l ] in
  let left = [ local_get at; local_get last; num I32_lt_u ] in
  let byte_at k = [ local_get at; load Memory_access.I32_load8_u ~align:0 ~offset:k ] in
  let nan_given = [ i64_const canonical_nan; num F64_reinterpret_i64; Wasm_instr.Return ] in
  let signed value = instructions [ value; [ f64_const (-1.0); f64_const 1.0; local_get negative; Wasm_instr.Select; num F64_mul; Wasm_instr.Return ] ] in
  let edge_stopped byte = instructions [ left; [ if_ ]; byte; [ i32_const ascii_end; num I32_ge_u; if_ ]; stop; [ Wasm_instr.End; Wasm_instr.End ] ] in
  let digits ~in_fraction =
    let full =
      if in_fraction then instructions [ [ local_get read; num I32_eqz; num I32_eqz; if_ ]; set long 1; [ Wasm_instr.End ] ]
      else instructions [ [ local_get read; num I32_eqz; if_ ]; step scale 1; [ Wasm_instr.Else ]; set long 1; [ Wasm_instr.End ] ]
    in
    let counted = if in_fraction then step fraction 1 else [] in
    instructions [
      [ block; loop ]; left; [ num I32_eqz; Wasm_instr.Br_if 1 ];
      byte_at 0; [ code '0'; num I32_sub; local_tee read; i32_const 9; num I32_gt_u; Wasm_instr.Br_if 1 ];
      set any 1; step at 1;
      [ local_get mantissa; num I64_eqz; local_get read; num I32_eqz; num I32_and; if_ ]; counted;
      [ Wasm_instr.Else; local_get significant; i32_const digits_most; num I32_lt_u; if_;
        local_get mantissa; i64_const 10L; num I64_mul; local_get read; num I64_extend_i32_u; num I64_add;
        local_set mantissa ];
      step significant 1; counted; [ Wasm_instr.Else ]; full; [ Wasm_instr.End; Wasm_instr.End; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    ]
  in
  let infinity_word = "Infinity" in
  let infinity_matched =
    instructions (List.init (String.length infinity_word) (fun k -> instructions [ byte_at k; [ code infinity_word.[k]; num I32_eq; num I32_and ] ]))
  in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee at; local_get at; load_word; num I32_add;
      Strings_runtime.text_start; num I32_add; local_set last; local_get at;
      Strings_runtime.text_start; num I32_add; local_set at;
      block; loop; local_get at; local_get last; num I32_ge_u; Wasm_instr.Br_if 1; local_get at;
      load_byte; local_set read ];
    whitespace_test_instructions read;
    [ num I32_eqz; Wasm_instr.Br_if 1; local_get at; i32_const 1; num I32_add; local_set at;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    edge_stopped (byte_at 0);
    [ block; loop; local_get last; local_get at; num I32_le_u; Wasm_instr.Br_if 1;
      local_get last; i32_const 1; num I32_sub; load_byte; local_set read ];
    whitespace_test_instructions read;
    [ num I32_eqz; Wasm_instr.Br_if 1; local_get last; i32_const 1; num I32_sub;
      local_set last; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    edge_stopped [ local_get last; i32_const 1; num I32_sub; load_byte ];
    [ local_get at; local_get last; num I32_eq; if_; f64_const 0.0; Wasm_instr.Return; Wasm_instr.End;
      local_get at; local_set unsigned_at; local_get at; load_byte; local_tee read; code '-'; num I32_eq;
      local_tee negative; local_get read; code '+'; num I32_eq; num I32_or; if_ ];
    step at 1;
    [ Wasm_instr.End;
      local_get last; local_get at; num I32_sub; i32_const (String.length infinity_word); num I32_eq; if_; i32_const 1 ];
    infinity_matched;
    [ if_ ]; signed [ f64_const Float.infinity ]; [ Wasm_instr.End; Wasm_instr.End ];
    [ local_get at; local_get unsigned_at; num I32_eq; local_get last; local_get at; num I32_sub; i32_const 2; num I32_ge_u; num I32_and; if_ ];
    byte_at 0; [ code '0'; num I32_eq; if_ ];
    byte_at 1; [ i32_const 0x20; num I32_or; local_tee read; code 'x'; num I32_eq; local_get read; code 'o'; num I32_eq; num I32_or;
      local_get read; code 'b'; num I32_eq; num I32_or; if_;
      local_get read; code 'x'; num I32_eq; local_set radix_hex;
      i32_const 9; i32_const 7; i32_const 1; local_get read; code 'o'; num I32_eq; Wasm_instr.Select; local_get radix_hex; Wasm_instr.Select;
      local_set radix_limit; local_get at; i32_const 2; num I32_add; local_tee radix_at; local_get last; num I32_ge_u; if_ ];
    nan_given;
    [ Wasm_instr.End; block; loop; local_get radix_at; local_get last; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get radix_at; load_byte; local_tee read; code '0'; num I32_sub; local_get radix_limit; num I32_le_u;
      local_get read; i32_const 0x20; num I32_or; code 'a'; num I32_sub; i32_const 5; num I32_le_u; local_get radix_hex; num I32_and;
      num I32_or; num I32_eqz; if_ ];
    nan_given;
    [ Wasm_instr.End ];
    step radix_at 1;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    stop;
    [ Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
    digits ~in_fraction:false;
    left; [ if_ ]; byte_at 0; [ code '.'; num I32_eq; if_ ]; step at 1; digits ~in_fraction:true; [ Wasm_instr.End; Wasm_instr.End ];
    [ local_get any; num I32_eqz; if_ ]; nan_given; [ Wasm_instr.End ];
    left; [ if_ ]; byte_at 0; [ i32_const 0x20; num I32_or; code 'e'; num I32_eq; if_ ]; step at 1;
    left; [ if_ ]; byte_at 0; [ local_tee read; code '-'; num I32_eq; local_tee exponent_negative; local_get read; code '+'; num I32_eq; num I32_or; if_ ];
    step at 1; [ Wasm_instr.End; Wasm_instr.End ];
    [ block; loop ]; left; [ num I32_eqz; Wasm_instr.Br_if 1 ];
    byte_at 0; [ code '0'; num I32_sub; local_tee read; i32_const 9; num I32_gt_u; Wasm_instr.Br_if 1 ];
    step at 1; step exponent_digits 1;
    [ local_get exponent_digits; i32_const exponent_digits_most; num I32_le_u; if_;
      local_get exponent; i32_const 10; num I32_mul; local_get read; num I32_add; local_set exponent; Wasm_instr.Else ];
    set long 1; [ Wasm_instr.End; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get exponent_digits; num I32_eqz; if_ ]; nan_given; [ Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
    [ local_get at; local_get last; num I32_ne; if_ ]; nan_given; [ Wasm_instr.End ];
    [ local_get mantissa; num I64_eqz; if_ ]; signed [ f64_const 0.0 ]; [ Wasm_instr.End ];
    [ local_get long; if_ ]; stop; [ Wasm_instr.End ];
    [ i32_const 0; local_get exponent; num I32_sub; local_get exponent; local_get exponent_negative; Wasm_instr.Select;
      local_get scale; num I32_add; local_get fraction; num I32_sub; local_tee power;
      i32_const exact_power_most; num I32_gt_s; local_get power; i32_const (- exact_power_most); num I32_lt_s; num I32_or; if_ ];
    stop;
    [ Wasm_instr.End;
      i32_const 0; local_get power; num I32_sub; local_get power; local_get power; i32_const 0; num I32_lt_s; Wasm_instr.Select;
      local_set exponent; f64_const 1.0; local_set tens;
      block; loop; local_get exponent; num I32_eqz; Wasm_instr.Br_if 1; local_get tens; f64_const 10.0; num F64_mul; local_set tens ];
    step exponent (-1);
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End;
      local_get power; i32_const 0; num I32_ge_s; if_ ];
    signed [ local_get mantissa; num F64_convert_i64_s; local_get tens; num F64_mul ];
    [ Wasm_instr.End ];
    signed [ local_get mantissa; num F64_convert_i64_s; local_get tens; num F64_div ];
  ]

let routines ~uses ~allocate ~new_array ~value_push ~sizes_import ~values_import ~global ~trap
    ~number_text_at : Runtime_routine.chosen list =
  let array : Runtime_routine.t = {
    signature = { parameters = []; results = [ I64 ] };
    locals = List.init 10 (fun i -> if i < 9 then Value_type.I32 else Value_type.I64);
    body = array_instructions ~allocate ~new_array ~value_push ~sizes_import ~values_import ~global;
  } in
  let number : Runtime_routine.t = {
    signature = { parameters = [ I64 ]; results = [ F64 ] };
    locals = [ I32; I32; I32; I32; I64; I32; I32; I32; I32; I32; I32; I32; I32; I32; F64; I32; I32; I32; I32 ];
    body = number_instructions ~trap ~text_at:number_text_at;
  } in
  if (not uses.arguments) && not uses.numbers then []
  else
    [ Runtime_routine.chosen ~wanted:uses.arguments array; Runtime_routine.chosen ~wanted:uses.numbers number ]
