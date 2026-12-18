open Runtime_instr
open Numeric_op

let record_form = 1
let array_form = 2
let collection_form = 3
let leaf_plan = -1
let text_plan = -2
let header = Memory_layout.heap_header_bytes
let plan_bits = 24

let names = [| "release_owned" |]
let count = Array.length names

let load32 offset = load Memory_access.I32_load ~align:2 ~offset
let load64 offset = load Memory_access.I64_load ~align:3 ~offset

let header_freed ~free ~r =
  [ local_get r; i32_const header; num I32_sub; local_get r; i32_const header; num I32_sub; load32 0;
    i32_const header; num I32_add; call free ]

let release_instructions ~free ~text_dropped ~table =
  let at = 0 and plan = 1 and head = 2 and h = 3 and r = 4 and d = 5 and n = 6 and i = 7 and e = 8 and c = 9 and k = 10 and stride = 11 in
  let texts = 12 and entry = 13 and stop = 14 in
  let pushed address =
    instructions [
      address;
      [ local_set at; local_get c; i32_const text_plan; num I32_eq; if_; local_get at; call text_dropped; Wasm_instr.Else; local_get at; if_;
        local_get at; i32_const header; num I32_sub;
        local_get head; num I64_extend_i32_u;
        local_get c; num I64_extend_i32_u; i64_const 32L; num I64_shl; num I64_or;
        local_get at; i32_const header; num I32_sub; load32 0; i32_const header; num I32_add; num I32_ctz;
        num I64_extend_i32_u; i64_const 56L; num I64_shl; num I64_or;
        store Memory_access.I64_store ~align:3 ~offset:0;
        local_get at; local_set head; Wasm_instr.End; Wasm_instr.End ];
    ]
  in
  let counted body = instructions [ [ i32_const 0; local_set i; block; loop; local_get i; local_get n; num I32_ge_u; Wasm_instr.Br_if 1 ]; body; [ local_get i; i32_const 1; num I32_add; local_set i; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ] ] in
  let block_freed = [ local_get r; i32_const header; num I32_sub; i32_const 1; local_get k; num I32_shl; call free ] in
  instructions [
    [ i32_const 0; local_set head; local_get plan; local_set c ];
    pushed [ local_get at ];
    [ block; loop; local_get head; num I32_eqz; Wasm_instr.Br_if 1;
      local_get head; local_tee r; i32_const header; num I32_sub; load64 0; local_tee h; num I32_wrap_i64; local_set head;
      local_get h; i64_const 32L; num I64_shr_u; num I32_wrap_i64; i32_const ((1 lsl plan_bits) - 1); num I32_and; local_set plan;
      local_get h; i64_const 56L; num I64_shr_u; num I32_wrap_i64; local_set k;
      i32_const table; local_get plan; i32_const 2; num I32_shl; num I32_add; load32 0; local_tee d; load32 0 ];
    [ i32_const record_form; num I32_eq; if_;
      local_get r; load32 Memory_layout.record_items_offset; local_set e; local_get d; load32 4; local_set n ];
    counted
      (instructions [
         [ local_get d; local_get i; i32_const 3; num I32_shl; num I32_add; load32 12; local_set c ];
         pushed [ local_get e; local_get d; local_get i; i32_const 3; num I32_shl; num I32_add; load32 8; num I32_add; load64 0; num I32_wrap_i64 ] ]);
    [ local_get e; local_get r; i32_const Memory_layout.object_record_bytes; num I32_add; num I32_ne; if_ ];
    header_freed ~free ~r:e;
    [ Wasm_instr.End ];
    block_freed;
    [ Wasm_instr.End ];
    [ local_get d; load32 0; i32_const array_form; num I32_eq; if_;
      local_get r; load32 Memory_layout.record_items_offset; local_set e; local_get d; load32 4; local_tee c;
      i32_const leaf_plan; num I32_ne; if_; local_get r; load32 Memory_layout.record_length_offset; local_set n ];
    counted (pushed [ local_get e; local_get i; i32_const 3; num I32_shl; num I32_add; load64 0; num I32_wrap_i64 ]);
    [ Wasm_instr.End; local_get e; local_get r; i32_const Memory_layout.inline_room; num I32_add; num I32_ne; if_ ];
    header_freed ~free ~r:e;
    [ Wasm_instr.End ];
    block_freed;
    [ Wasm_instr.End ];
    [ local_get d; load32 0; i32_const collection_form; num I32_eq; if_;
      local_get r; load32 Maps_runtime.entries_offset; local_set e; local_get d; load32 8; local_set stride;
      local_get d; load32 4; local_tee c; i32_const leaf_plan; num I32_ne; local_get e; num I32_eqz; num I32_eqz; num I32_and; if_;
      local_get r; load32 Maps_runtime.used_offset; local_set n ];
    counted (pushed [ local_get e; local_get i; local_get stride; num I32_mul; num I32_add; load64 8; num I32_wrap_i64 ]);
    [ Wasm_instr.End ];
    Maps_runtime.texts_dropped_instructions ~text_dropped ~at:r ~texts ~entry ~stop;
    [ local_get e; if_ ];
    header_freed ~free ~r:e;
    [ Wasm_instr.End; local_get r; load32 Maps_runtime.buckets_offset; local_tee e; if_;
      local_get e; i32_const 1; i32_const 64; local_get r; load32 Maps_runtime.shift_offset; num I32_sub; num I32_shl;
      i32_const 3; num I32_shl; call free; Wasm_instr.End ];
    block_freed;
    [ Wasm_instr.End ];
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

let routines ~free ~text_dropped ~table : Runtime_routine.t array =
  [| { signature = { parameters = [ I32; I32 ]; results = [] }; locals = List.init 13 (fun j -> if j = 1 then Value_type.I64 else Value_type.I32);
       body = release_instructions ~free ~text_dropped ~table } |]
