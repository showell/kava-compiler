open Runtime_instr
open Numeric_op

let load_word = load Memory_access.I32_load ~align:2 ~offset:0
let store_word = store Memory_access.I32_store ~align:2 ~offset:0

let load_length = load Memory_access.I64_load ~align:3 ~offset:String_layout.bytes_offset
let store_length = store Memory_access.I64_store ~align:3 ~offset:String_layout.bytes_offset
let load_units = load Memory_access.I64_load ~align:3 ~offset:String_layout.units_offset
let store_units = store Memory_access.I64_store ~align:3 ~offset:String_layout.units_offset

let load_text_byte = load Memory_access.I32_load8_u ~align:0 ~offset:String_layout.text_offset

let text_start = i32_const String_layout.text_offset

let floor_word = Memory_layout.floor_word
let high_word = Memory_layout.high_word

let word_bits = 32

let page_bits = 16
let page_bytes = 1 lsl page_bits

let least_listed_block = 8

let growth_cap = 65535

let block_size_instructions count_instructions =
  instructions [
    [ i32_const 1; i32_const word_bits ];
    count_instructions;
    [ i32_const (String_layout.text_offset - 1); num I32_add; num I32_clz; num I32_sub; num I32_shl ];
  ]

let taken_instructions table =
  let count = 0 and head = 5 and block_local = 6 in
  instructions [
    [ i32_const (table + Memory_layout.head_offset word_bits); local_get count; i32_const 1; num I32_sub; num I32_clz;
      i32_const 2; num I32_shl; num I32_sub; local_tee head ];
    [ load_word; local_tee block_local; num I32_eqz; num I32_eqz; local_get block_local;
      i32_const (table + floor_word); load_word; num I32_ge_u; num I32_and; if_ ];
    [ local_get head; local_get block_local; load_word; store_word; local_get block_local;
      Wasm_instr.Return; Wasm_instr.End ];
  ]

let free_instructions table =
  let block_local = 0 and size = 1 and head = 2 in
  let high = i32_const (table + high_word) in
  instructions [
    [ local_get size; i32_const least_listed_block; num I32_lt_u; local_get block_local;
      i32_const (table + floor_word); load_word; num I32_lt_u; num I32_or; if_;
      Wasm_instr.Return; Wasm_instr.End ];
    [ i32_const (table + Memory_layout.head_offset (word_bits - 1)); local_get size; num I32_clz; i32_const 2; num I32_shl;
      num I32_sub; local_set head ];
    [ local_get block_local; local_get head; load_word; store_word; local_get head;
      local_get block_local; store_word ];
    [ high; local_get block_local; high; load_word; local_get block_local; high; load_word;
      num I32_gt_u; Wasm_instr.Select; store_word ];
  ]

type free_body = Listing | Poisoning

let poisoned_free_instructions =
  let at = 0 and size = 1 and end_local = 2 in
  instructions [
    [ local_get at; load Memory_access.I64_load ~align:0 ~offset:0; i64_const (-1L); num I64_eq; if_;
      Wasm_instr.Unreachable; Wasm_instr.End ];
    [ local_get size; local_get size; i32_const 1; num I32_sub; num I32_and; if_;
      Wasm_instr.Unreachable; Wasm_instr.End ];
    [ local_get at; local_get size; num I32_add; local_set end_local ];
    [ block; loop; local_get end_local; local_get at; num I32_sub; i32_const 8; num I32_lt_u;
      Wasm_instr.Br_if 1; local_get at; i64_const (-1L);
      store Memory_access.I64_store ~align:0 ~offset:0;
      local_get at; i32_const 8; num I32_add; local_set at; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ block; loop; local_get at; local_get end_local; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get at; i32_const 0xFF; store Memory_access.I32_store8 ~align:0 ~offset:0;
      local_get at; i32_const 1; num I32_add; local_set at; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

let floor_instructions table = [ i32_const (table + floor_word); local_get 0; store_word ]

let lists_reset_instructions table =
  let mark = 0 and head = 1 and block_local = 2 in
  let high = i32_const (table + high_word) in
  instructions [
    [ i32_const (table + floor_word); local_get mark; store_word; high; load_word;
      local_get mark; num I32_lt_u; if_; Wasm_instr.Return; Wasm_instr.End ];
    [ i32_const table; local_set head; block; loop; block; loop ];
    [ local_get head; load_word; local_tee block_local; local_get mark; num I32_lt_u;
      Wasm_instr.Br_if 1; local_get head; local_get block_local; load_word; store_word;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get head; i32_const 4; num I32_add; local_tee head; i32_const (table + floor_word);
      num I32_lt_u; Wasm_instr.Br_if 0; Wasm_instr.End; Wasm_instr.End ];
    [ high; local_get mark; i32_const 1; num I32_sub; store_word ];
  ]

let out_of_memory_instructions ~area ~out_of_memory =
  instructions [
    [ i32_const out_of_memory; local_set 0;
      i32_const (String.length Memory_layout.out_of_memory_text); local_set 1 ];
    Printing_runtime.file_written ~area ~file:2 ~wrote:3;
    [ i32_const 1; call 1; Wasm_instr.Unreachable ];
  ]

let bump_instructions ~area ~out_of_memory heap =
  let count = 0 and start = 1 and end_local = 2 and lacking = 3 and doubled = 4 in
  let stop = out_of_memory_instructions ~area ~out_of_memory in
  let memory_end = [ Wasm_instr.Memory_size; i32_const page_bits; num I32_shl ] in
  let refused = [ i32_const (-1); num I32_eq ] in
  let bigger first second =
    [ local_get first; local_get second; local_get first; local_get second; num I32_gt_u;
      Wasm_instr.Select ]
  in
  instructions [
    [ global_get heap; local_tee start; local_get count; num I32_add ];
    [ i32_const 7; num I32_add; i32_const (-8); num I32_and; local_tee end_local;
      local_get start; num I32_lt_u; if_ ];
    stop;
    [ Wasm_instr.End; local_get end_local; global_set heap ];
    [ local_get end_local ];
    memory_end;
    [ num I32_gt_u; if_; local_get end_local ];
    memory_end;
    [ num I32_sub; i32_const (page_bytes - 1); num I32_add; i32_const page_bits; num I32_shr_u; local_set lacking ];
    [ i32_const growth_cap; Wasm_instr.Memory_size; num I32_sub; Wasm_instr.Memory_size;
      i32_const growth_cap; Wasm_instr.Memory_size; num I32_sub; Wasm_instr.Memory_size;
      num I32_lt_u; Wasm_instr.Select; local_set doubled ];
    bigger lacking doubled;
    [ Wasm_instr.Memory_grow ];
    refused;
    [ if_; local_get lacking; Wasm_instr.Memory_grow ];
    refused;
    [ if_ ];
    stop;
    [ Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
    [ local_get start ];
  ]

let boxed_instructions local =
  [ local_get local; num I64_extend_i32_u; i64_const String_layout.tag_bits; num I64_or ]

let concat_instructions allocate =
  let first = 2 and second = 3 and first_count = 4 and second_count = 5 and made = 6 in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee first; load_word; local_set first_count ];
    [ local_get 1; num I32_wrap_i64; local_tee second; load_word; local_set second_count ];
    block_size_instructions [ local_get first_count; local_get second_count; num I32_add ];
    [ call allocate; local_tee made; local_get first_count; local_get second_count ];
    [ num I32_add; num I64_extend_i32_u; store_length ];
    [ local_get made; local_get first; load_units; local_get second; load_units; num I64_add;
      store_units ];
    [ local_get made; text_start; num I32_add; local_get first; text_start; num I32_add ];
    [ local_get first_count; Wasm_instr.Memory_copy ];
    [ local_get made; text_start; num I32_add; local_get first_count; num I32_add ];
    [ local_get second; text_start; num I32_add; local_get second_count; Wasm_instr.Memory_copy ];
    boxed_instructions made;
  ]

let equal_instructions =
  let first = 2 and second = 3 and count = 4 and place = 5 in
  instructions [
    [ local_get 0; local_get 1; num I64_eq; if_; i32_const 1; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get 0; num I32_wrap_i64; local_tee first; load_word ];
    [ local_get 1; num I32_wrap_i64; local_tee second; load_word; local_tee count ];
    [ num I32_ne; if_; i32_const 0; Wasm_instr.Return; Wasm_instr.End ];
    [ block; loop; local_get place; local_get count; num I32_ge_u; Wasm_instr.Br_if 1 ];
    [ local_get first; local_get place; num I32_add; load_text_byte ];
    [ local_get second; local_get place; num I32_add; load_text_byte ];
    [ num I32_ne; if_; i32_const 0; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End ];
    [ i32_const 1 ];
  ]

let compare_instructions =
  let first = 2 and second = 3 and first_count = 4 and second_count = 5 and shorter = 6 in
  let place = 7 and first_byte = 8 and second_byte = 9 and start = 10 in
  let first_lead = first_count and second_lead = second_count in
  let byte_at text at = [ local_get text; local_get at; num I32_add; load_text_byte ] in
  let astral local = [ local_get local; i32_const String_layout.lead_four_bytes; num I32_ge_u ] in
  let from_e000 local =
    [ local_get local; i32_const String_layout.lead_e000; num I32_ge_u; local_get local;
      i32_const String_layout.lead_four_bytes;
      num I32_lt_u; num I32_and ]
  in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee first; load_word; local_set first_count ];
    [ local_get 1; num I32_wrap_i64; local_tee second; load_word; local_set second_count ];
    [ local_get first_count; local_get second_count; local_get first_count; local_get second_count;
      num I32_lt_u; Wasm_instr.Select; local_set shorter ];
    [ block; loop; local_get place; local_get shorter; num I32_ge_u; Wasm_instr.Br_if 1 ];
    byte_at first place;
    [ local_set first_byte ];
    byte_at second place;
    [ local_tee second_byte; local_get first_byte; num I32_ne; Wasm_instr.Br_if 1 ];
    [ local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End ];
    [ local_get place; local_get shorter; num I32_eq; if_ ];
    [ local_get first_count; local_get second_count; num I32_gt_u; local_get first_count;
      local_get second_count; num I32_lt_u; num I32_sub; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get place; local_set start; block; loop ];
    byte_at first start;
    [ i32_const String_layout.continuation_mask; num I32_and; i32_const String_layout.continuation_low;
      num I32_ne; Wasm_instr.Br_if 1 ];
    [ local_get start; i32_const 1; num I32_sub; local_set start; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End ];
    byte_at first start;
    [ local_set first_lead ];
    byte_at second start;
    [ local_set second_lead ];
    astral first_lead;
    from_e000 second_lead;
    [ num I32_and; if_; i32_const (-1); Wasm_instr.Return; Wasm_instr.End ];
    astral second_lead;
    from_e000 first_lead;
    [ num I32_and; if_; i32_const 1; Wasm_instr.Return; Wasm_instr.End ];
    [ i32_const (-1); i32_const 1; local_get first_byte; local_get second_byte; num I32_lt_u;
      Wasm_instr.Select ];
  ]

let length_instructions =
  [ local_get 0; num I32_wrap_i64; load_units; num F64_convert_i64_u ]

let number_joined_instructions ~concat3 ~scratch ~text =
  let count = 3 in
  let at = i32_const scratch in
  instructions [
    [ local_get 0; i32_const (scratch + String_layout.text_offset); call text; local_set count ];
    [ at; local_get count; num I64_extend_i32_u; store_length ];
    [ at; local_get count; num I64_extend_i32_u; store_units ];
    [ local_get 1; i64_const (String_layout.boxed_bits scratch); local_get 2; call concat3 ];
  ]

let concat3_instructions allocate =
  let made = 9 in
  let unboxed operand =
    [ local_get operand; num I32_wrap_i64; local_tee (3 + operand); load_word; i32_const 0;
      local_get (3 + operand); Wasm_instr.Select; local_set (6 + operand) ]
  in
  let units operand =
    [ local_get (3 + operand); load_units; i64_const 0L; local_get (3 + operand); Wasm_instr.Select ]
  in
  let all_counts = [ local_get 6; local_get 7; num I32_add; local_get 8; num I32_add ] in
  let copied operand before =
    instructions [
      [ local_get made; text_start; num I32_add ];
      before;
      [ local_get (3 + operand); text_start; num I32_add; local_get (6 + operand);
        Wasm_instr.Memory_copy ];
    ]
  in
  instructions [
    unboxed 0; unboxed 1; unboxed 2;
    block_size_instructions all_counts;
    [ call allocate; local_tee made ];
    all_counts;
    [ num I64_extend_i32_u; store_length; local_get made ];
    units 0; units 1; [ num I64_add ]; units 2; [ num I64_add; store_units ];
    copied 0 [];
    copied 1 [ local_get 6; num I32_add ];
    copied 2 [ local_get 6; num I32_add; local_get 7; num I32_add ];
    boxed_instructions made;
  ]

let past_character_instructions ~lead ~seen ~place =
  [ local_get seen; i32_const 1; num I32_add; local_get lead; i32_const String_layout.lead_four_bytes;
    num I32_ge_u; num I32_add; local_set seen;
    local_get place; i32_const 1; num I32_add; local_get lead; i32_const String_layout.lead_two_bytes;
    num I32_ge_u; num I32_add; local_get lead; i32_const String_layout.lead_three_bytes; num I32_ge_u;
    num I32_add; local_get lead; i32_const String_layout.lead_four_bytes; num I32_ge_u; num I32_add;
    local_set place ]

let slice_instructions ~allocate ~trap ~cut =
  let start = 1 and end_local = 2 and text = 3 and from = 4 and to_ = 5 and place = 6 in
  let seen = 7 and from_byte = 8 and count = 9 and made = 10 and units = 11 in
  let lead = count in
  let clamped index into =
    [ local_get index; num F64_trunc; f64_const 0.0; local_get index; local_get index; num F64_eq;
      Wasm_instr.Select; local_set index; local_get units; local_get index; num F64_add;
      f64_const 0.0; num F64_max; local_get index; local_get units; num F64_min; local_get index;
      f64_const 0.0; num F64_lt; Wasm_instr.Select; num I32_trunc_f64_u; local_set into ]
  in
  let walked unit =
    instructions [
      [ block; loop; local_get seen; local_get unit; num I32_ge_u; Wasm_instr.Br_if 1;
        local_get text; local_get place; num I32_add; load_text_byte; local_set lead ];
      past_character_instructions ~lead ~seen ~place;
      [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End;
        local_get seen; local_get unit; num I32_ne; if_; i32_const cut;
        i32_const (String.length Memory_layout.cut_text); f64_const 0.0; i32_const 0; i32_const 0;
        i32_const 0; call trap; Wasm_instr.End ];
    ]
  in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_units; num F64_convert_i64_u;
      local_set units ];
    clamped start from;
    clamped end_local to_;
    [ local_get to_; local_get from; local_get to_; local_get from; num I32_gt_u;
      Wasm_instr.Select; local_set to_ ];
    [ local_get text; load_word; local_get text; load_units; num I32_wrap_i64; num I32_eq;
      local_get to_; local_get from; num I32_eq; num I32_or; if_; local_get from;
      local_set from_byte; local_get to_; local_get from; num I32_sub; local_set count;
      Wasm_instr.Else ];
    walked from;
    [ local_get place; local_set from_byte ];
    walked to_;
    [ local_get place; local_get from_byte; num I32_sub; local_set count; Wasm_instr.End ];
    block_size_instructions [ local_get count ];
    [ call allocate; local_tee made; local_get count; num I64_extend_i32_u; store_length ];
    [ local_get made; local_get to_; local_get from; num I32_sub; num I64_extend_i32_u;
      store_units ];
    [ local_get made; text_start; num I32_add; local_get text; text_start; num I32_add;
      local_get from_byte; num I32_add; local_get count; Wasm_instr.Memory_copy ];
    boxed_instructions made;
  ]

let handed_instructions ~write ~separator =
  let text = 1 in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; text_start; num I32_add ];
    [ local_get text; load_word; call write ];
    [ i32_const separator; i32_const 1; call write ];
  ]

type routines = {
  allocate : Runtime_routine.t;
  concat : Runtime_routine.t;
  equal : Runtime_routine.t;
  length : Runtime_routine.t;
  number_joined : Runtime_routine.t;
  print : Runtime_routine.t;
  write : Runtime_routine.t;
  compare : Runtime_routine.t;
  concat3 : Runtime_routine.t;
  free : Runtime_routine.t;
  floor : Runtime_routine.t;
  lists_reset : Runtime_routine.t;
  slice : Runtime_routine.t;
}

let repeat n value_type = List.init n (fun _ -> value_type)

let routines ~allocate ~concat3 ~heap ~table ~write ~number_text ~space ~newline ~scratch ~trap ~cut ~area ~out_of_memory ~free_body =
  let routine parameters results locals body : Runtime_routine.t =
    { signature = { parameters; results }; locals; body }
  in
  {
    allocate = routine [ I32 ] [ I32 ] (repeat 6 Value_type.I32)
        (instructions [ taken_instructions table; bump_instructions ~area ~out_of_memory heap ]);
    concat = routine [ I64; I64 ] [ I64 ] (repeat 5 Value_type.I32) (concat_instructions allocate);
    equal = routine [ I64; I64 ] [ I32 ] (repeat 4 Value_type.I32) equal_instructions;
    length = routine [ I64 ] [ F64 ] [] length_instructions;
    number_joined = routine [ F64; I64; I64 ] [ I64 ] [ I32 ]
        (number_joined_instructions ~concat3 ~scratch ~text:number_text);
    print = routine [ I64 ] [] [ I32 ] (handed_instructions ~write ~separator:newline);
    write = routine [ I64 ] [] [ I32 ] (handed_instructions ~write ~separator:space);
    compare = routine [ I64; I64 ] [ I32 ] (repeat 9 Value_type.I32) compare_instructions;
    concat3 = routine [ I64; I64; I64 ] [ I64 ] (repeat 7 Value_type.I32) (concat3_instructions allocate);
    free =
      routine [ I32; I32 ] [] [ I32 ]
        (match free_body with Listing -> free_instructions table | Poisoning -> poisoned_free_instructions);
    floor = routine [ I32 ] [] [] (floor_instructions table);
    lists_reset = routine [ I32 ] [] [ I32; I32 ] (lists_reset_instructions table);
    slice = routine [ I64; F64; F64 ] [ I64 ] (List.init 9 (fun i -> if i < 8 then Value_type.I32 else Value_type.F64))
        (slice_instructions ~allocate ~trap ~cut);
  }
