open Runtime_instr
open Numeric_op

type frees = Freeing of int | Kept

let values_code = 2
let items_code = 3
let numbers_code = 14
let booleans_code = 16
let raw_items_code = 17
let words_code = 18

let array_tag = 0xFFFB

let header_bits code = Int64.shift_left (Int64.of_int code) Memory_layout.kind_code_shift

let tag_bits = header_bits array_tag

let value_shift = 3
let byte_shift = 0

let header = Memory_layout.heap_header_bytes
let inline_room = Memory_layout.inline_room

let load_record_word offset = load Memory_access.I64_load ~align:3 ~offset
let store_record_word offset = store Memory_access.I64_store ~align:3 ~offset
let load_low_word offset = load Memory_access.I32_load ~align:2 ~offset
let load_items = load_low_word Memory_layout.record_items_offset
let load_length = load_record_word Memory_layout.record_length_offset
let numbers_stored = store Memory_access.F64_store ~align:3 ~offset:0
let values_stored = store Memory_access.I64_store ~align:3 ~offset:0
let bytes_stored = store Memory_access.I32_store8 ~align:0 ~offset:0

let old_freed_instructions ~free ~record ~old ~place ~inline =
  match free with
  | Kept -> []
  | Freeing routine ->
      instructions [
        [ local_get record; load_low_word place; local_tee old; local_get record; i32_const inline;
          num I32_add; num I32_ne; if_ ];
        [ local_get old; i32_const header; num I32_sub; local_get old; i32_const header; num I32_sub;
          load_low_word 0; i32_const header; num I32_add; call routine; Wasm_instr.End ];
      ]

let too_big_payload = -8 - header

let class_payload_instructions asked =
  [ i32_const too_big_payload;
    i32_const 1; i32_const Strings_runtime.word_bits; local_get asked; i32_const 1; num I32_sub;
    num I32_clz; num I32_sub; num I32_shl; i32_const header; num I32_sub;
    local_get asked; i32_const 1; num I32_sub; i32_const 0; num I32_lt_s; Wasm_instr.Select ]

let item_address_instructions ~record ~index ~shift =
  [ local_get record; load_items; local_get index; num I32_trunc_f64_u; i32_const shift;
    num I32_shl; num I32_add ]

let inside_instructions ~record ~index =
  [ local_get index; f64_const 0.0; num F64_ge; local_get index; local_get record; load_length;
    num F64_convert_i64_u; num F64_lt; num I32_and; local_get index; num F64_trunc;
    local_get index; num F64_eq; num I32_and ]

let new_instructions allocate =
  let count = 0 and shift = 1 and code = 2 and room = 3 and asked = 4 and block_local = 5 in
  let record = 6 in
  instructions [
    [ local_get count; local_get shift; num I32_shl; local_tee room; i32_const Memory_layout.least_room;
      local_get room; i32_const Memory_layout.least_room; num I32_gt_u; Wasm_instr.Select;
      i32_const 7; num I32_add; i32_const (-8); num I32_and; i32_const (inline_room + header); num I32_add;
      local_set asked ];
    class_payload_instructions asked;
    [ local_tee asked; i32_const inline_room; num I32_sub; local_set room; local_get asked;
      i32_const header; num I32_add; call allocate; local_tee block_local ];
    [ local_get code; num I64_extend_i32_u; i64_const (Int64.of_int Memory_layout.kind_code_shift);
      num I64_shl; local_get asked; num I64_extend_i32_u; num I64_or; store_record_word 0 ];
    [ local_get block_local; i32_const header; num I32_add; local_tee record; local_get count;
      num I64_extend_i32_u; store_record_word Memory_layout.record_length_offset ];
    [ local_get record; local_get room; local_get shift; num I32_shr_u; num I64_extend_i32_u;
      store_record_word Memory_layout.record_capacity_offset ];
    [ local_get record; local_get record; i32_const inline_room; num I32_add; num I64_extend_i32_u;
      store_record_word Memory_layout.record_items_offset ];
    [ local_get record; num I64_extend_i32_u; i64_const tag_bits; num I64_or ];
  ]

let reading_instructions ~shift ~load_item =
  let array = 0 and index = 1 and record = 2 in
  instructions [
    [ local_get array; num I32_wrap_i64; local_set record ];
    inside_instructions ~record ~index;
    [ num I32_eqz; if_; Wasm_instr.Unreachable; Wasm_instr.End ];
    item_address_instructions ~record ~index ~shift;
    [ load_item ];
  ]

let storing_instructions ~store_item ~push ~shift =
  let array = 0 and index = 1 and x = 2 and record = 3 in
  instructions [
    [ local_get array; num I32_wrap_i64; local_set record ];
    inside_instructions ~record ~index;
    [ if_ ];
    item_address_instructions ~record ~index ~shift;
    [ local_get x; store_item; local_get x; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get index; local_get record; load_length; num F64_convert_i64_u; num F64_ne; if_;
      Wasm_instr.Unreachable; Wasm_instr.End ];
    [ local_get array; local_get x; call push; Wasm_instr.Drop; local_get x ];
  ]

let appending_instructions ~store_item ~allocate ~free ~shift ~grown =
  let array = 0 and x = 1 and record = 2 and length = 3 and room = 4 and asked = 5 in
  let items = 6 and old = 7 in
  instructions [
    [ local_get array; num I32_wrap_i64; local_set record ];
    [ local_get record; load_low_word Memory_layout.record_length_offset; local_set length;
      local_get record; load_low_word Memory_layout.record_capacity_offset; local_set room ];
    [ local_get length; local_get room; num I32_ge_u; if_; local_get room; i32_const (shift + 1);
      num I32_shl; i32_const header; num I32_add; local_set asked ];
    class_payload_instructions asked;
    [ local_tee asked; i32_const header; num I32_add; call allocate; local_tee items ];
    [ i64_const (header_bits grown); local_get asked; num I64_extend_i32_u; num I64_or;
      store_record_word 0 ];
    [ local_get items; i32_const header; num I32_add; local_tee items; local_get record; load_items;
      local_get length; i32_const shift; num I32_shl; Wasm_instr.Memory_copy ];
    old_freed_instructions ~free ~record ~old ~place:Memory_layout.record_items_offset ~inline:inline_room;
    [ local_get record; local_get items; num I64_extend_i32_u;
      store_record_word Memory_layout.record_items_offset; local_get record; local_get asked;
      i32_const shift; num I32_shr_u; num I64_extend_i32_u;
      store_record_word Memory_layout.record_capacity_offset; Wasm_instr.End ];
    [ local_get record; load_items; local_get length; i32_const shift; num I32_shl; num I32_add;
      local_get x; store_item ];
    [ local_get record; local_get length; i32_const 1; num I32_add; local_tee length;
      num I64_extend_i32_u; store_record_word Memory_layout.record_length_offset; local_get length;
      num F64_convert_i32_u ];
  ]

let reserving_instructions ~allocate ~free =
  let array = 0 and count = 1 and shift = 2 and record = 3 and length = 4 and wanted = 5 in
  let asked = 6 and items = 7 and old = 8 in
  instructions [
    [ local_get array; num I32_wrap_i64; local_set record ];
    [ local_get record; load_low_word Memory_layout.record_length_offset; local_tee length;
      local_get count; num I32_wrap_i64; num I32_add; local_tee wanted; local_get record;
      load_low_word Memory_layout.record_capacity_offset; num I32_gt_u; if_ ];
    [ local_get wanted; local_get shift; num I32_shl; i32_const header; num I32_add; local_set asked ];
    class_payload_instructions asked;
    [ local_tee asked; i32_const header; num I32_add; call allocate; local_tee items;
      i64_const (header_bits raw_items_code); i64_const (header_bits items_code);
      local_get record; i32_const header; num I32_sub; load_record_word 0;
      i64_const (Int64.of_int Memory_layout.kind_code_shift); num I64_shr_u;
      i64_const (Int64.of_int booleans_code); num I64_ge_u; Wasm_instr.Select; local_get asked;
      num I64_extend_i32_u; num I64_or; store_record_word 0 ];
    [ local_get items; i32_const header; num I32_add; local_tee items; local_get record; load_items;
      local_get length; local_get shift; num I32_shl; Wasm_instr.Memory_copy ];
    old_freed_instructions ~free ~record ~old ~place:Memory_layout.record_items_offset ~inline:inline_room;
    [ local_get record; local_get items; num I64_extend_i32_u;
      store_record_word Memory_layout.record_items_offset; local_get record; local_get asked;
      local_get shift; num I32_shr_u; num I64_extend_i32_u;
      store_record_word Memory_layout.record_capacity_offset; Wasm_instr.End ];
  ]

let joining_instructions allocate =
  let array = 0 and separator = 1 and items = 2 and length = 3 and gap = 4 and bytes = 5 in
  let units = 6 and at = 7 and item = 8 and made = 9 and cursor = 10 and written = 11 in
  let count_word = load_low_word String_layout.bytes_offset in
  let units_word = load_record_word String_layout.units_offset in
  let text local = [ local_get local; i32_const String_layout.text_offset; num I32_add ] in
  let item_read =
    [ local_get items; local_get at; i32_const value_shift; num I32_shl; num I32_add;
      load_record_word 0; num I32_wrap_i64; local_set item ]
  in
  let walk body =
    instructions [
      [ i32_const 0; local_set at; block; loop; local_get at; local_get length; num I32_ge_u;
        Wasm_instr.Br_if 1 ];
      item_read;
      body;
      [ local_get at; i32_const 1; num I32_add; local_set at; Wasm_instr.Br 0; Wasm_instr.End;
        Wasm_instr.End ];
    ]
  in
  let copied from =
    [ local_get from; count_word; local_set written; local_get cursor; local_get from;
      i32_const String_layout.text_offset; num I32_add; local_get written; Wasm_instr.Memory_copy;
      local_get cursor; local_get written; num I32_add; local_set cursor ]
  in
  instructions [
    [ local_get array; num I32_wrap_i64; local_tee written; load_items; local_set items;
      local_get written; load_low_word Memory_layout.record_length_offset; local_set length;
      local_get separator; num I32_wrap_i64; local_set gap ];
    [ local_get length; if_; local_get length; i32_const 1; num I32_sub; local_tee at; local_get gap;
      count_word; num I32_mul; local_set bytes; local_get at; local_get gap; units_word;
      num I32_wrap_i64; num I32_mul; local_set units; Wasm_instr.End ];
    walk [ local_get bytes; local_get item; count_word; num I32_add; local_set bytes;
           local_get units; local_get item; units_word; num I32_wrap_i64; num I32_add; local_set units ];
    Strings_runtime.block_size_instructions [ local_get bytes ];
    [ call allocate; local_tee made; local_get bytes; num I64_extend_i32_u;
      store_record_word String_layout.bytes_offset; local_get made; local_get units;
      num I64_extend_i32_u; store_record_word String_layout.units_offset ];
    text made;
    [ local_set cursor ];
    walk (instructions [ [ local_get at; if_ ]; copied gap; [ Wasm_instr.End ]; copied item ]);
    [ local_get made; num I64_extend_i32_u; i64_const String_layout.tag_bits; num I64_or ];
  ]

type routines = {
  new_array : Runtime_routine.t;
  item : Runtime_routine.t;
  store : Runtime_routine.t;
  push : Runtime_routine.t;
  value_item : Runtime_routine.t;
  value_store : Runtime_routine.t;
  value_push : Runtime_routine.t;
  byte_item : Runtime_routine.t;
  byte_store : Runtime_routine.t;
  byte_push : Runtime_routine.t;
  reserve : Runtime_routine.t;
  join : Runtime_routine.t;
  word_item : Runtime_routine.t;
  word_store : Runtime_routine.t;
  word_push : Runtime_routine.t;
}

let i32s n = List.init n (fun _ -> Value_type.I32)

let routines ~push ~value_push ~byte_push ~word_push ~allocate ~free =
  let routine parameters results locals body : Runtime_routine.t =
    { signature = { parameters; results }; locals; body }
  in
  let load_value = load Memory_access.I64_load ~align:3 ~offset:0 in
  {
    new_array = routine [ I32; I32; I32 ] [ I64 ] (i32s 4) (new_instructions allocate);
    item = routine [ I64; F64 ] [ F64 ] [ I32 ]
        (reading_instructions ~shift:value_shift ~load_item:(load Memory_access.F64_load ~align:3 ~offset:0));
    store = routine [ I64; F64; F64 ] [ F64 ] [ I32 ]
        (storing_instructions ~store_item:numbers_stored ~push ~shift:value_shift);
    push = routine [ I64; F64 ] [ F64 ] (i32s 6)
        (appending_instructions ~store_item:numbers_stored ~allocate ~free ~shift:value_shift ~grown:items_code);
    value_item = routine [ I64; F64 ] [ I64 ] [ I32 ] (reading_instructions ~shift:value_shift ~load_item:load_value);
    value_store = routine [ I64; F64; I64 ] [ I64 ] [ I32 ]
        (storing_instructions ~store_item:values_stored ~push:value_push ~shift:value_shift);
    value_push = routine [ I64; I64 ] [ F64 ] (i32s 6)
        (appending_instructions ~store_item:values_stored ~allocate ~free ~shift:value_shift ~grown:items_code);
    byte_item = routine [ I64; F64 ] [ I32 ] [ I32 ]
        (reading_instructions ~shift:byte_shift ~load_item:(load Memory_access.I32_load8_u ~align:0 ~offset:0));
    byte_store = routine [ I64; F64; I32 ] [ I32 ] [ I32 ]
        (storing_instructions ~store_item:bytes_stored ~push:byte_push ~shift:byte_shift);
    byte_push = routine [ I64; I32 ] [ F64 ] (i32s 6)
        (appending_instructions ~store_item:bytes_stored ~allocate ~free ~shift:byte_shift ~grown:raw_items_code);
    reserve = routine [ I64; I64; I32 ] [] (i32s 6) (reserving_instructions ~allocate ~free);
    join = routine [ I64; I64 ] [ I64 ] (i32s 10) (joining_instructions allocate);
    word_item = routine [ I64; F64 ] [ I64 ] [ I32 ] (reading_instructions ~shift:value_shift ~load_item:load_value);
    word_store = routine [ I64; F64; I64 ] [ I64 ] [ I32 ]
        (storing_instructions ~store_item:values_stored ~push:word_push ~shift:value_shift);
    word_push = routine [ I64; I64 ] [ F64 ] (i32s 6)
        (appending_instructions ~store_item:values_stored ~allocate ~free ~shift:value_shift ~grown:raw_items_code);
  }
