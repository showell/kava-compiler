(* The runtime's plain objects: Objects.roc's two routines, ported line for
   line from roc-js-interpreter's wasm/roc/Objects.roc and held byte for
   byte by runtime.txt. An object is js-x86's: a block whose header holds
   the kind code 4 (Object) and the bytes asked, then the record
   (Memory_layout's object_record_bytes), then room for its first entries.
   A value that is one is NaN-boxed with the tag 0xFFFC and the record's
   address. A full object grows its entries to an Entries block (kind 5)
   of twice its capacity; the old block is freed when the module frees and
   it is a block of its own. Every key is found at compile time, so there
   is no table: its two words stay 0. *)

open Runtime_instr
open Numeric_op

let object_code = 4
let entries_code = 5
let object_tag = 0xFFFC
let tag_bits = Arrays_runtime.header_bits object_tag

let header = Memory_layout.heap_header_bytes

(* The bytes a new object's block asks past its header: the record and room
   for its first entries. *)
let object_asked = Memory_layout.object_record_bytes + (Memory_layout.object_first_entries * Memory_layout.entry_bytes)

let store_record_word offset = store Memory_access.I64_store ~align:3 ~offset

(* new(): the block's header, then the record: no keys, room for the first
   entries, the entries just past it, no table. *)
let new_instructions allocate =
  let block_local = 0 and record = 1 in
  let stored offset value = instructions [ [ local_get record ]; value; [ store_record_word offset ] ] in
  instructions [
    [ i32_const (object_asked + header); call allocate; local_tee block_local;
      i64_const (Int64.add (Arrays_runtime.header_bits object_code) (Int64.of_int object_asked));
      store_record_word 0; local_get block_local; i32_const header; num I32_add; local_set record ];
    stored 0 [ i64_const 0L ];
    stored 8 [ i64_const (Int64.of_int Memory_layout.object_first_entries) ];
    stored Memory_layout.record_items_offset
      [ local_get record; i32_const Memory_layout.object_record_bytes; num I32_add; num I64_extend_i32_u ];
    stored 24 [ i64_const 0L ];
    stored 32 [ i64_const 0L ];
    [ local_get record; num I64_extend_i32_u; i64_const tag_bits; num I64_or ];
  ]

(* grow(record): an Entries block of twice the entries, the full entries
   copied in, its address and the doubled capacity stored. *)
let grow_instructions ~allocate ~free =
  let record = 0 and room = 1 and asked = 2 and entries = 3 and old = 4 in
  instructions [
    [ local_get record; Arrays_runtime.load_low_word Memory_layout.record_capacity_offset; local_tee room;
      i32_const (Memory_layout.entry_shift + 1); num I32_shl; local_tee asked; i32_const header;
      num I32_add; call allocate; local_tee entries ];
    [ i64_const (Arrays_runtime.header_bits entries_code); local_get asked; num I64_extend_i32_u;
      num I64_or; store_record_word 0 ];
    [ local_get entries; i32_const header; num I32_add; local_tee entries; local_get record;
      Arrays_runtime.load_items; local_get room; i32_const Memory_layout.entry_shift; num I32_shl;
      Wasm_instr.Memory_copy ];
    Arrays_runtime.old_freed_instructions ~free ~record ~old ~place:Memory_layout.record_items_offset
      ~inline:Memory_layout.object_record_bytes
      ~size_instructions:[ local_get room; i32_const Memory_layout.entry_shift; num I32_shl ];
    [ local_get record; local_get entries; num I64_extend_i32_u;
      store_record_word Memory_layout.record_items_offset; local_get record; local_get room;
      i32_const 1; num I32_shl; num I64_extend_i32_u; store_record_word Memory_layout.record_capacity_offset ];
  ]

type routines = { new_object : Runtime_routine.t; grow : Runtime_routine.t }

let routines ~allocate ~free =
  {
    new_object = { signature = { parameters = []; results = [ I64 ] }; locals = [ I32; I32 ];
                   body = new_instructions allocate };
    grow = { signature = { parameters = [ I32 ]; results = [] }; locals = [ I32; I32; I32; I32 ];
             body = grow_instructions ~allocate ~free };
  }
