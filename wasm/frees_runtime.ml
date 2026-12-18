open Runtime_instr
open Numeric_op

let text_dropped_routine = 0
let release_record_routine = 1
let append_routine = 2
let pass_mark_routine = 3
let pass_end_routine = 4
let pass_exit_routine = 5
let text_shared_routine = 6
let texts_shared_routine = 7
let names = [| "text_dropped"; "release_record"; "append"; "pass_mark"; "pass_end"; "pass_exit"; "text_shared"; "texts_shared" |]

let count = Array.length names

let load_word = load Memory_access.I32_load ~align:2 ~offset:0
let header = Memory_layout.heap_header_bytes

let block_freed ~free local =
  [ local_get local; i32_const header; num I32_sub; local_get local; i32_const header; num I32_sub;
    load_word; i32_const header; num I32_add; call free ]

let skipped_at_zero at = [ local_get at; num I32_eqz; if_; Wasm_instr.Return; Wasm_instr.End ]

let load_count = load Memory_access.I32_load ~align:2 ~offset:String_layout.count_offset
let store_count = store Memory_access.I32_store ~align:2 ~offset:String_layout.count_offset

let poisoned_count_stopped ~(free_body : Strings_runtime.free_body) local =
  match free_body with
  | Listing -> []
  | Poisoning -> [ local_get local; i32_const (-2); num I32_ge_u; if_; Wasm_instr.Unreachable; Wasm_instr.End ]

let text_dropped_instructions ~free ~heap_start ~free_body =
  let at = 0 and count = 1 in
  instructions [
    [ local_get at; i32_const heap_start; num I32_lt_u; if_; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get at; load_count; local_set count ];
    poisoned_count_stopped ~free_body count;
    [ local_get count; num I32_eqz; if_; local_get at ];
    Strings_runtime.block_size_instructions [ local_get at; load_word ];
    [ call free; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get at; local_get count; i32_const 1; num I32_sub; store_count ];
  ]

let text_shared_instructions ~heap_start ~free_body =
  let s = 0 and at = 1 and count = 2 in
  instructions [
    [ local_get s; num I32_wrap_i64; local_tee at; i32_const heap_start; num I32_ge_u; if_ ];
    [ local_get at; load_count; local_set count ];
    poisoned_count_stopped ~free_body count;
    [ local_get at; local_get count; i32_const 1; num I32_add; store_count; Wasm_instr.End; local_get s ];
  ]

let texts_shared_instructions ~text_shared =
  let a = 0 and record = 1 and length = 2 and items = 3 and i = 4 in
  instructions [
    [ local_get a; num I32_wrap_i64; local_tee record; load_word; local_set length;
      local_get record; load Memory_access.I32_load ~align:2 ~offset:Memory_layout.record_items_offset; local_set items ];
    [ block; loop; local_get i; local_get length; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get items; local_get i; i32_const 3; num I32_shl; num I32_add;
      load Memory_access.I64_load ~align:3 ~offset:0; call text_shared; Wasm_instr.Drop;
      local_get i; i32_const 1; num I32_add; local_set i; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

let release_record_instructions ~free =
  let at = 0 and inline = 1 and items = 2 in
  instructions [
    skipped_at_zero at;
    [ local_get at; load Memory_access.I32_load ~align:2 ~offset:Memory_layout.record_items_offset; local_tee items;
      local_get at; local_get inline; num I32_add; num I32_ne; if_ ];
    block_freed ~free items;
    [ Wasm_instr.End ];
    block_freed ~free at;
  ]

let load_units = load Memory_access.I64_load ~align:3 ~offset:String_layout.units_offset
let store_units = store Memory_access.I64_store ~align:3 ~offset:String_layout.units_offset
let store_length = store Memory_access.I64_store ~align:3 ~offset:String_layout.bytes_offset

let append_instructions ~allocate ~text_dropped ~heap_start =
  let s = 0 and x = 1 and site = 2 and sa = 3 and xa = 4 and sb = 5 and xb = 6 in
  let joined = 7 and made = 8 and units = 9 in
  let size bytes = Strings_runtime.block_size_instructions [ local_get bytes ] in
  let text local = [ local_get local; i32_const String_layout.text_offset; num I32_add ] in
  instructions [
    [ local_get s; num I32_wrap_i64; local_tee sa; load_word; local_tee sb;
      local_get x; num I32_wrap_i64; local_tee xa; load_word; local_tee xb; num I32_add; local_set joined ];
    [ local_get sa; load_units; local_get xa; load_units; num I64_add; local_set units ];
    [ local_get s; local_get site; num I64_eq; local_get sa; load_count; num I32_eqz; num I32_and;
      local_get sa; i32_const heap_start; num I32_ge_u; num I32_and ];
    size joined;
    size sb;
    [ num I32_eq; num I32_and; if_ ];
    text sa;
    [ local_get sb; num I32_add ];
    text xa;
    [ local_get xb; Wasm_instr.Memory_copy ];
    [ local_get sa; local_get joined; num I64_extend_i32_u; store_length;
      local_get sa; local_get units; store_units; local_get s; Wasm_instr.Return; Wasm_instr.End ];
    size joined;
    [ call allocate; local_tee made; local_get joined; num I64_extend_i32_u; store_length;
      local_get made; local_get units; store_units ];
    text made;
    text sa;
    [ local_get sb; Wasm_instr.Memory_copy ];
    text made;
    [ local_get sb; num I32_add ];
    text xa;
    [ local_get xb; Wasm_instr.Memory_copy ];
    [ local_get site; num I32_wrap_i64; call text_dropped ];
    [ local_get made; num I64_extend_i32_u; i64_const String_layout.tag_bits; num I64_or ];
  ]

let pass_mark_instructions ~table ~heap =
  let at = 0 in
  instructions [
    [ i32_const (table + Memory_layout.floor_word); load_word; num I64_extend_i32_u; i64_const 32L; num I64_shl ];
    [ i32_const (table + Memory_layout.floor_word); global_get heap; local_tee at; store Memory_access.I32_store ~align:2 ~offset:0 ];
    [ local_get at; num I64_extend_i32_u; num I64_or ];
  ]

let pass_end_listing_instructions ~heap ~lists_reset =
  [ local_get 0; num I32_wrap_i64; global_set heap; local_get 0; num I32_wrap_i64; call lists_reset; local_get 0 ]

let pass_end_poisoning_instructions ~heap =
  let mark = 0 and at = 1 and end_local = 2 in
  instructions [
    [ local_get mark; num I32_wrap_i64; local_set at; global_get heap; local_set end_local ];
    [ block; loop; local_get at; local_get end_local; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get at; i64_const (-1L); store Memory_access.I64_store ~align:3 ~offset:0;
      local_get at; i32_const 8; num I32_add; local_set at; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get mark; i64_const (-4294967296L); num I64_and; local_get end_local; num I64_extend_i32_u; num I64_or ];
  ]

let pass_exit_instructions ~table =
  [ i32_const (table + Memory_layout.floor_word); local_get 0; i64_const 32L; num I64_shr_u; num I32_wrap_i64;
    store Memory_access.I32_store ~align:2 ~offset:0 ]

let routines ~first ~allocate ~free ~lists_reset ~table ~heap ~heap_start ~(free_body : Strings_runtime.free_body) : Runtime_routine.t array =
  let text_dropped = first + text_dropped_routine and text_shared = first + text_shared_routine in
  [| { signature = { parameters = [ I32 ]; results = [] }; locals = [ I32 ]; body = text_dropped_instructions ~free ~heap_start ~free_body };
     { signature = { parameters = [ I32; I32 ]; results = [] }; locals = [ I32 ]; body = release_record_instructions ~free };
     { signature = { parameters = [ I64; I64; I64 ]; results = [ I64 ] };
       locals = [ I32; I32; I32; I32; I32; I32; I64 ]; body = append_instructions ~allocate ~text_dropped ~heap_start };
     { signature = { parameters = []; results = [ I64 ] }; locals = [ I32 ]; body = pass_mark_instructions ~table ~heap };
     (match free_body with
      | Listing -> { signature = { parameters = [ I64 ]; results = [ I64 ] }; locals = [ I32; I32 ]; body = pass_end_listing_instructions ~heap ~lists_reset }
      | Poisoning -> { signature = { parameters = [ I64 ]; results = [ I64 ] }; locals = [ I32; I32 ]; body = pass_end_poisoning_instructions ~heap });
     { signature = { parameters = [ I64 ]; results = [] }; locals = []; body = pass_exit_instructions ~table };
     { signature = { parameters = [ I64 ]; results = [ I64 ] }; locals = [ I32; I32 ]; body = text_shared_instructions ~heap_start ~free_body };
     { signature = { parameters = [ I64 ]; results = [] }; locals = [ I32; I32; I32; I32 ]; body = texts_shared_instructions ~text_shared } |]
