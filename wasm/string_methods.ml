open Runtime_instr
open Numeric_op

let trim_routine = 0
let cased_routine = 1
let repeat_routine = 2
let pad_end_routine = 3
let replace_all_routine = 4
let split_routine = 5

let names = [| "string_trim"; "string_cased"; "string_repeat"; "string_pad_end"; "string_replace_all"; "string_split" |]

let count = Array.length names

let routine_of_key = function
  | "trim" -> Some trim_routine
  | "to_upper_case" | "to_lower_case" -> Some cased_routine
  | "repeat" -> Some repeat_routine
  | "pad_end" -> Some pad_end_routine
  | "replace_all" -> Some replace_all_routine
  | "split" -> Some split_routine
  | _ -> None

type argument = Text_argument | Number_argument

let keys = [ "trim"; "to_upper_case"; "to_lower_case"; "repeat"; "pad_end"; "replace_all"; "split" ]

let arguments_of_key = function
  | "trim" | "to_upper_case" | "to_lower_case" -> Some []
  | "repeat" -> Some [ Number_argument ]
  | "pad_end" -> Some [ Number_argument; Text_argument ]
  | "replace_all" -> Some [ Text_argument; Text_argument ]
  | "split" -> Some [ Text_argument ]
  | _ -> None

let is_bounded key : bool = key = "repeat" || key = "replace_all"

let stop_text key ~line =
  let noted text = Some (Printf.sprintf "%s (line %d)" text line) in
  match key with
  | "to_upper_case" | "to_lower_case" -> noted (Printf.sprintf "unsupported: `%s` on a string with non-ASCII text" key)
  | "repeat" -> noted "unsupported: `repeat` of anything but a whole number of times"
  | "pad_end" -> noted "unsupported: `pad_start` or `pad_end` other than to a whole length with ASCII text"
  | "replace_all" -> noted "unsupported: `replace_all` but of a string by a string without `$`, or `replace_all` of the empty string"
  | "split" -> noted "unsupported: `split` into characters of a string with a character past U+FFFF"
  | _ -> None

let too_long_text ~line = Printf.sprintf "RangeError: Invalid string length (line %d)" line

let most_times = 100_000_000L

let longest_string = 536_870_888L

let load_word = Strings_runtime.load_word
let load_units = Strings_runtime.load_units
let store_length = Strings_runtime.store_length
let store_units = Strings_runtime.store_units
let text_start = Strings_runtime.text_start

let byte_stored ~made ~place ~b =
  [ local_get made; local_get place; num I32_add; local_get b;
    store Memory_access.I32_store8 ~align:0 ~offset:String_layout.text_offset ]

let text_address ~text ~place = [ local_get text; text_start; num I32_add; local_get place; num I32_add ]

let stopped ~trap ~why ~why_length =
  [ local_get why; local_get why_length; f64_const 0.0; i32_const 0; i32_const 0; i32_const 0; call trap;
    Wasm_instr.Unreachable ]

let string_made ~allocate ~count ~made ~units =
  instructions [
    Strings_runtime.block_size_instructions [ local_get count ];
    [ call allocate; local_tee made; local_get count; num I64_extend_i32_u; store_length; local_get made ];
    units;
    [ store_units ];
  ]

let ascii ~text = [ local_get text; load_word; local_get text; load_units; num I32_wrap_i64; num I32_eq ]

let is local value = [ local_get local; i32_const value; num I32_eq ]

let space_width ~text ~place ~limit ~w ~b0 ~b1 ~b2 =
  let fits n = [ local_get place; i32_const n; num I32_add; local_get limit; num I32_le_u ] in
  let combined op parts = instructions (List.hd parts :: List.rev (List.rev_map (fun p -> instructions [ p; [ num op ] ]) (List.tl parts))) in
  let all = combined I32_and and any = combined I32_or in
  instructions [
    [ i32_const 0; local_set w ];
    String_reads.byte_instructions ~text ~place ~ahead:0;
    [ local_tee b0; i32_const 0x20; num I32_eq; local_get b0; i32_const 9; num I32_sub; i32_const 5; num I32_lt_u;
      num I32_or; if_; i32_const 1; local_set w; Wasm_instr.Else ];
    is b0 0xC2; fits 2; [ num I32_and; if_ ];
    String_reads.byte_instructions ~text ~place ~ahead:1;
    [ i32_const 0xA0; num I32_eq; i32_const 1; num I32_shl; local_set w; Wasm_instr.Else ];
    [ local_get b0; i32_const 0xE1; num I32_sub; i32_const (0xEF - 0xE1 + 1); num I32_lt_u ];
    fits 3;
    [ num I32_and; if_ ];
    String_reads.byte_instructions ~text ~place ~ahead:1;
    [ local_set b1 ];
    String_reads.byte_instructions ~text ~place ~ahead:2;
    [ local_set b2 ];
    any [
      all [ is b0 0xE1; is b1 0x9A; is b2 0x80 ];
      all [ is b0 0xE2; is b1 0x80;
            any [ [ local_get b2; i32_const 0x80; num I32_sub; i32_const 11; num I32_lt_u ]; is b2 0xA8; is b2 0xA9; is b2 0xAF ] ];
      all [ is b0 0xE2; is b1 0x81; is b2 0x9F ];
      all [ is b0 0xE3; is b1 0x80; is b2 0x80 ];
      all [ is b0 0xEF; is b1 0xBB; is b2 0xBF ];
    ];
    [ i32_const 3; num I32_mul; local_set w; Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
  ]

let trim_instructions allocate =
  let text = 1 and size = 2 and start = 3 and stop = 4 and w = 5 and b0 = 6 and b1 = 7 and b2 = 8 in
  let place = 9 and made = 10 and count = 11 and cut = 12 in
  let width ~limit = space_width ~text ~place ~limit ~w ~b0 ~b1 ~b2 in
  let ending k =
    instructions [
      [ local_get stop; local_get start; num I32_sub; i32_const k; num I32_ge_u; if_;
        local_get stop; i32_const k; num I32_sub; local_set place ];
      width ~limit:stop;
      [ local_get w; i32_const k; num I32_eq; if_; local_get stop; i32_const k; num I32_sub; local_set stop;
        local_get cut; i32_const 1; num I32_add; local_set cut; Wasm_instr.Br 2; Wasm_instr.End; Wasm_instr.End ];
    ]
  in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size ];
    [ block; loop; local_get start; local_get size; num I32_ge_u; Wasm_instr.Br_if 1; local_get start; local_set place ];
    width ~limit:size;
    [ local_get w; num I32_eqz; Wasm_instr.Br_if 1; local_get start; local_get w; num I32_add; local_set start;
      local_get cut; i32_const 1; num I32_add; local_set cut; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get size; local_set stop; block; loop; local_get stop; local_get start; num I32_le_u; Wasm_instr.Br_if 1 ];
    ending 1; ending 2; ending 3;
    [ Wasm_instr.Br 1; Wasm_instr.End; Wasm_instr.End ];
    [ local_get stop; local_get start; num I32_sub; local_set count ];
    string_made ~allocate ~count ~made
      ~units:[ local_get text; load_units; local_get cut; num I64_extend_i32_u; num I64_sub ];
    [ local_get made; text_start; num I32_add ];
    text_address ~text ~place:start;
    [ local_get count; Wasm_instr.Memory_copy ];
    Strings_runtime.boxed_instructions made;
  ]

let cased_instructions ~allocate ~trap =
  let upper = 1 and why = 2 and why_length = 3 and text = 4 and size = 5 and made = 6 and place = 7 and b = 8 in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size ];
    ascii ~text;
    [ num I32_eqz; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End ];
    string_made ~allocate ~count:size ~made ~units:[ local_get size; num I64_extend_i32_u ];
    [ block; loop; local_get place; local_get size; num I32_ge_u; Wasm_instr.Br_if 1 ];
    String_reads.byte_instructions ~text ~place ~ahead:0;
    [ local_set b; local_get b; i32_const 0x20; num I32_xor; local_get b; local_get b; i32_const 0x61; i32_const 0x41;
      local_get upper; Wasm_instr.Select; num I32_sub; i32_const 26; num I32_lt_u; Wasm_instr.Select; local_set b ];
    byte_stored ~made ~place ~b;
    [ local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.boxed_instructions made;
  ]

let whole_below_cap given =
  [ local_get given; num F64_trunc; local_get given; num F64_eq; local_get given; f64_const (Int64.to_float most_times);
    num F64_lt; num I32_and ]

let repeat_instructions ~allocate ~trap =
  let given = 1 and why = 2 and why_length = 3 and long = 4 and long_length = 5 in
  let text = 6 and size = 7 and total = 8 and made = 9 and place = 10 and times = 11 in
  instructions [
    whole_below_cap given;
    [ local_get given; f64_const 0.0; num F64_ge; num I32_and; num I32_eqz; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End; local_get given; num I64_trunc_f64_s; local_set times ];
    [ local_get 0; num I32_wrap_i64; local_tee text; load_units; local_get times; num I64_mul;
      i64_const longest_string; num I64_gt_s; if_ ];
    stopped ~trap ~why:long ~why_length:long_length;
    [ Wasm_instr.End ];
    [ local_get text; load_word; local_tee size; num I64_extend_i32_u; local_get times; num I64_mul; num I32_wrap_i64;
      local_set total ];
    string_made ~allocate ~count:total ~made ~units:[ local_get text; load_units; local_get times; num I64_mul ];
    [ block; loop; local_get place; local_get total; num I32_ge_u; Wasm_instr.Br_if 1 ];
    text_address ~text:made ~place;
    [ local_get text; text_start; num I32_add; local_get size; Wasm_instr.Memory_copy;
      local_get place; local_get size; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.boxed_instructions made;
  ]

let pad_end_instructions ~allocate ~trap =
  let given = 1 and why = 3 and why_length = 4 and text = 5 and size = 6 and fill = 7 and fill_size = 8 in
  let made = 9 and place = 10 and total = 11 and chunk = 12 and target = 13 in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size;
      local_get 2; num I32_wrap_i64; local_tee fill; load_word; local_set fill_size ];
    ascii ~text;
    ascii ~text:fill;
    [ num I32_and ];
    whole_below_cap given;
    [ num I32_and; num I32_eqz; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End ];
    [ local_get given; f64_const 0.0; num F64_max; num I64_trunc_f64_s; local_set target ];
    [ local_get target; num I32_wrap_i64; local_get size; local_get target; local_get size; num I64_extend_i32_u;
      num I64_gt_s; local_get fill_size; i32_const 0; num I32_ne; num I32_and; Wasm_instr.Select; local_set total ];
    string_made ~allocate ~count:total ~made ~units:[ local_get total; num I64_extend_i32_u ];
    [ local_get made; text_start; num I32_add; local_get text; text_start; num I32_add; local_get size;
      Wasm_instr.Memory_copy; local_get size; local_set place ];
    [ block; loop; local_get place; local_get total; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get total; local_get place; num I32_sub; local_tee chunk; local_get fill_size; local_get chunk;
      local_get fill_size; num I32_lt_u; Wasm_instr.Select; local_set chunk ];
    text_address ~text:made ~place;
    [ local_get fill; text_start; num I32_add; local_get chunk; Wasm_instr.Memory_copy;
      local_get place; local_get chunk; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.boxed_instructions made;
  ]

let matched_at ~text ~place ~sought ~count ~offset ~found =
  instructions [
    [ i32_const 1; local_set found; i32_const 0; local_set offset; block; loop; local_get offset; local_get count;
      num I32_ge_u; Wasm_instr.Br_if 1; local_get text; local_get place; num I32_add; local_get offset; num I32_add;
      Strings_runtime.load_text_byte; local_get sought; local_get offset; num I32_add; Strings_runtime.load_text_byte;
      num I32_ne; if_; i32_const 0; local_set found; Wasm_instr.Br 2; Wasm_instr.End;
      local_get offset; i32_const 1; num I32_add; local_set offset; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

let replace_all_instructions ~allocate ~trap =
  let why = 3 and why_length = 4 and long = 5 and long_length = 6 and text = 7 and size = 8 and sought = 9 in
  let sought_size = 10 and with_ = 11 and with_size = 12 and place = 13 and matches = 14 and offset = 15 in
  let found = 16 and made = 17 and out = 18 and total = 19 and b = 20 in
  let units =
    [ local_get text; load_units; local_get matches; num I64_extend_i32_u; local_get with_; load_units;
      local_get sought; load_units; num I64_sub; num I64_mul; num I64_add ]
  in
  let matched = matched_at ~text ~place ~sought ~count:sought_size ~offset ~found in
  let fits = [ local_get place; local_get sought_size; num I32_add; local_get size; num I32_le_u ] in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size;
      local_get 1; num I32_wrap_i64; local_tee sought; load_word; local_set sought_size;
      local_get 2; num I32_wrap_i64; local_tee with_; load_word; local_set with_size ];
    [ block; loop; local_get place; local_get with_size; num I32_ge_u; Wasm_instr.Br_if 1 ];
    String_reads.byte_instructions ~text:with_ ~place ~ahead:0;
    [ i32_const 0x24; num I32_eq; local_get found; num I32_or; local_set found;
      local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get found; local_get sought_size; num I32_eqz; num I32_or; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End; i32_const 0; local_set place ];
    [ block; loop ];
    fits;
    [ num I32_eqz; Wasm_instr.Br_if 1 ];
    matched;
    [ local_get matches; local_get found; num I32_add; local_set matches;
      local_get place; local_get sought_size; i32_const 1; local_get found; Wasm_instr.Select; num I32_add; local_set place;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    units;
    [ i64_const longest_string; num I64_gt_s; if_ ];
    stopped ~trap ~why:long ~why_length:long_length;
    [ Wasm_instr.End; local_get size; num I64_extend_i32_u; local_get matches; num I64_extend_i32_u; local_get with_size;
      num I64_extend_i32_u; local_get sought_size; num I64_extend_i32_u; num I64_sub; num I64_mul; num I64_add;
      num I32_wrap_i64; local_set total ];
    string_made ~allocate ~count:total ~made ~units;
    [ i32_const 0; local_set place; block; loop; local_get place; local_get size; num I32_ge_u; Wasm_instr.Br_if 1;
      i32_const 0; local_set found ];
    fits;
    [ if_ ];
    matched;
    [ Wasm_instr.End; local_get found; if_ ];
    text_address ~text:made ~place:out;
    [ local_get with_; text_start; num I32_add; local_get with_size; Wasm_instr.Memory_copy;
      local_get out; local_get with_size; num I32_add; local_set out;
      local_get place; local_get sought_size; num I32_add; local_set place; Wasm_instr.Else ];
    String_reads.byte_instructions ~text ~place ~ahead:0;
    [ local_set b ];
    byte_stored ~made ~place:out ~b;
    [ local_get out; i32_const 1; num I32_add; local_set out; local_get place; i32_const 1; num I32_add; local_set place;
      Wasm_instr.End; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.boxed_instructions made;
  ]

let split_instructions ~allocate ~trap ~new_array ~value_push =
  let why = 2 and why_length = 3 and text = 4 and size = 5 and sought = 6 and sought_size = 7 in
  let place = 8 and from = 9 and offset = 10 and found = 11 and made = 12 and count = 13 and units = 14 and b = 15 in
  let lead = 16 and array = 17 in
  let pushed ~to_ =
    instructions [
      [ local_get to_; local_get from; num I32_sub; local_set count ];
      [ local_get count; local_set units ];
      ascii ~text;
      [ num I32_eqz; if_; i32_const 0; local_set units; local_get from; local_set offset; block; loop;
        local_get offset; local_get to_; num I32_ge_u; Wasm_instr.Br_if 1 ];
      String_reads.byte_instructions ~text ~place:offset ~ahead:0;
      [ local_tee b; i32_const String_layout.continuation_mask; num I32_and; i32_const String_layout.continuation_low;
        num I32_ne; local_get units; num I32_add; local_get b; i32_const String_layout.lead_four_bytes; num I32_ge_u;
        num I32_add; local_set units; local_get offset; i32_const 1; num I32_add; local_set offset; Wasm_instr.Br 0;
        Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
      string_made ~allocate ~count ~made ~units:[ local_get units; num I64_extend_i32_u ];
      [ local_get made; text_start; num I32_add ];
      text_address ~text ~place:from;
      [ local_get count; Wasm_instr.Memory_copy; local_get array ];
      Strings_runtime.boxed_instructions made;
      [ call value_push; Wasm_instr.Drop ];
    ]
  in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size;
      local_get 1; num I32_wrap_i64; local_tee sought; load_word; local_set sought_size ];
    [ i32_const 0; i32_const Arrays_runtime.value_shift; i32_const Arrays_runtime.values_code; call new_array;
      local_set array ];
    [ local_get sought_size; num I32_eqz; if_ ];
    [ block; loop; local_get place; local_get size; num I32_ge_u; Wasm_instr.Br_if 1 ];
    String_reads.byte_instructions ~text ~place ~ahead:0;
    [ i32_const String_layout.lead_four_bytes; num I32_ge_u; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End; local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End;
      Wasm_instr.End ];
    [ i32_const 0; local_set place; block; loop; local_get place; local_get size; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get place; local_set from ];
    String_reads.byte_instructions ~text ~place ~ahead:0;
    [ local_tee lead; i32_const String_layout.lead_two_bytes; num I32_ge_u; i32_const 1; num I32_add; local_get lead;
      i32_const String_layout.lead_three_bytes; num I32_ge_u; num I32_add; local_get place; num I32_add; local_set place ];
    pushed ~to_:place;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End; local_get array; Wasm_instr.Return; Wasm_instr.End ];
    [ block; loop; local_get place; local_get sought_size; num I32_add; local_get size; num I32_gt_u; Wasm_instr.Br_if 1 ];
    matched_at ~text ~place ~sought ~count:sought_size ~offset ~found;
    [ local_get found; if_ ];
    pushed ~to_:place;
    [ local_get place; local_get sought_size; num I32_add; local_tee place; local_set from; Wasm_instr.Else;
      local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.End; Wasm_instr.Br 0; Wasm_instr.End;
      Wasm_instr.End ];
    pushed ~to_:size;
    [ local_get array ];
  ]

let routines ~allocate ~trap ~new_array ~value_push : Runtime_routine.t array =
  let i32s n = List.init n (fun _ -> Value_type.I32) in
  let i32s_then_i64 n = List.init (n + 1) (fun i -> if i < n then Value_type.I32 else Value_type.I64) in
  let routine parameters results locals body : Runtime_routine.t = { signature = { parameters; results }; locals; body } in
  [|
    routine [ I64 ] [ I64 ] (i32s 12) (trim_instructions allocate);
    routine [ I64; I32; I32; I32 ] [ I64 ] (i32s 5) (cased_instructions ~allocate ~trap);
    routine [ I64; F64; I32; I32; I32; I32 ] [ I64 ] (i32s_then_i64 5) (repeat_instructions ~allocate ~trap);
    routine [ I64; F64; I64; I32; I32 ] [ I64 ] (i32s_then_i64 8) (pad_end_instructions ~allocate ~trap);
    routine [ I64; I64; I64; I32; I32; I32; I32 ] [ I64 ] (i32s 14) (replace_all_instructions ~allocate ~trap);
    routine [ I64; I64; I32; I32 ] [ I64 ] (i32s_then_i64 13) (split_instructions ~allocate ~trap ~new_array ~value_push);
  |]
