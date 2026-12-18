open Runtime_instr
open Numeric_op

let object_code = 4
let entries_code = 5
let object_tag = 0xFFFC
let tag_bits = Arrays_runtime.header_bits object_tag

let header = Memory_layout.heap_header_bytes

let store_record_word offset = store Memory_access.I64_store ~align:3 ~offset

let asked_for_entries entries =
  let needed = header + Memory_layout.object_record_bytes + (entries * Memory_layout.entry_bytes) in
  let rec least_power_of_two k = if k >= needed then k else least_power_of_two (2 * k) in
  least_power_of_two 1 - header

let new_instructions allocate =
  let asked = 0 and block_local = 1 and record = 2 in
  let stored offset value = instructions [ [ local_get record ]; value; [ store_record_word offset ] ] in
  instructions [
    [ local_get asked; i32_const header; num I32_add; call allocate; local_tee block_local;
      i64_const (Arrays_runtime.header_bits object_code); local_get asked; num I64_extend_i32_u; num I64_or;
      store_record_word 0; local_get block_local; i32_const header; num I32_add; local_set record ];
    stored 0 [ i64_const 0L ];
    stored Memory_layout.record_capacity_offset
      [ local_get asked; i32_const Memory_layout.object_record_bytes; num I32_sub; i32_const Memory_layout.entry_shift;
        num I32_shr_u; num I64_extend_i32_u ];
    stored Memory_layout.record_items_offset
      [ local_get record; i32_const Memory_layout.object_record_bytes; num I32_add; num I64_extend_i32_u ];
    [ local_get record; num I64_extend_i32_u; i64_const tag_bits; num I64_or ];
  ]

let grow_instructions ~allocate ~free =
  let record = 0 and room = 1 and asked = 2 and entries = 3 and old = 4 in
  instructions [
    [ local_get record; Arrays_runtime.load_low_word Memory_layout.record_capacity_offset; local_tee room;
      i32_const (Memory_layout.entry_shift + 1); num I32_shl; i32_const header; num I32_add; local_set asked ];
    Arrays_runtime.class_payload_instructions asked;
    [ local_tee asked; i32_const header; num I32_add; call allocate; local_tee entries ];
    [ i64_const (Arrays_runtime.header_bits entries_code); local_get asked; num I64_extend_i32_u;
      num I64_or; store_record_word 0 ];
    [ local_get entries; i32_const header; num I32_add; local_tee entries; local_get record;
      Arrays_runtime.load_items; local_get room; i32_const Memory_layout.entry_shift; num I32_shl;
      Wasm_instr.Memory_copy ];
    Arrays_runtime.old_freed_instructions ~free ~record ~old ~place:Memory_layout.record_items_offset
      ~inline:Memory_layout.object_record_bytes;
    [ local_get record; local_get entries; num I64_extend_i32_u;
      store_record_word Memory_layout.record_items_offset; local_get record; local_get room;
      i32_const 1; num I32_shl; num I64_extend_i32_u; store_record_word Memory_layout.record_capacity_offset ];
  ]

type routines = { new_object : Runtime_routine.t; grow : Runtime_routine.t }

let routines ~allocate ~free =
  {
    new_object = { signature = { parameters = [ I32 ]; results = [ I64 ] }; locals = [ I32; I32 ];
                   body = new_instructions allocate };
    grow = { signature = { parameters = [ I32 ]; results = [] }; locals = [ I32; I32; I32; I32 ];
             body = grow_instructions ~allocate ~free };
  }
