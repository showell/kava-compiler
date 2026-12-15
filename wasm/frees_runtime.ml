(* The frees' routines (W8's L3): the OCaml's own group, not the Roc's, so
   tier R's held bytes stay the Roc's. Every module gets the group just
   past Arguments' two (Program_module), each routine its body where a code
   calls it and a stub where none does, so every index is one fixed fact.

   The releases give back the blocks of one value the lowering proved dead
   (Escapes' outcomes, Liveness.freeable_after), each through the block's
   free, so the poisoned free (Strings_runtime.Poisoning) sees every one:
   release_text(at) a string's block, release_record(at, inline) an
   array's or an object's items block (when it moved out of the record,
   [inline] bytes past it) and then its record's block. The lowering knows
   each site's kind, so neither reads a tag. An address of 0, a site's
   local never set, is skipped: a constant is never released.

   append(s, x, site) is `s + x` for a site the lowering proved may give
   up its previous value (Liveness.freeable_after), [site] that value (0
   before its first run). When s is that very block and the block's power
   of two holds the joined bytes, x's bytes are copied in place and both
   counts raised; else a new block of the joined bytes' power of two takes
   both, and the site's previous block is freed after. A string's block is
   the least power of two that holds its bytes, so its room is read from
   its count of bytes alone; and the blocks grow by doubling, so n appends
   copy O(total) bytes. A constant or a borrowed string never equals the
   site's block, so it is copied, never written.

   The pass reset's three (Pass_reset proves the loop): pass_mark() at the
   loop's head sets the free lists' floor to the heap's next address and
   answers the mark, that address in the low 32 bits and the floor before
   in the high 32; pass_end(mark) at each jump back hands the pass's heap
   back, the heap's next address set to the mark and every block listed at
   or above it dropped (Strings' lists_reset), answering the mark again;
   pass_exit(mark) at each exit puts the floor back. Under poison,
   pass_end fills the pass's span with 0xFF instead and answers a mark
   moved to the heap's next address, so nothing handed back is handed out
   again: a later read of it reads 0xFF, and a later free of a block in it
   traps (the poisoned free's double-free check). *)

open Runtime_instr
open Numeric_op

(* The group's order, and its names, for the name section. *)
let release_text_routine = 0
let release_record_routine = 1
let append_routine = 2
let pass_mark_routine = 3
let pass_end_routine = 4
let pass_exit_routine = 5
let names = [| "release_text"; "release_record"; "append"; "pass_mark"; "pass_end"; "pass_exit" |]

let count = Array.length names

let load_word = load Memory_access.I32_load ~align:2 ~offset:0
let header = Memory_layout.heap_header_bytes

(* The block whose header is [header] bytes before the address in [local]
   freed: its bytes are its header's and those the header says were asked
   (the low word of the header holds them: no block asks 2^31). *)
let block_freed ~free local =
  [ local_get local; i32_const header; num I32_sub; local_get local; i32_const header; num I32_sub;
    load_word; i32_const header; num I32_add; call free ]

let skipped_at_zero at = [ local_get at; num I32_eqz; if_; Wasm_instr.Return; Wasm_instr.End ]

(* release_text(at): the string freed by its class, String_layout's count
   of bytes made a block size as allocate's callers ask it. *)
let release_text_instructions ~free =
  let at = 0 in
  instructions [
    skipped_at_zero at;
    [ local_get at ];
    Strings_runtime.block_size_instructions [ local_get at; load_word ];
    [ call free ];
  ]

(* release_record(at, inline): local 2 the items' address. *)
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

(* append(s, x, site): locals 3 s's address, 4 x's, 5 s's bytes, 6 x's,
   7 the joined bytes, 8 the block made, 9 the site's block (all i32), 10
   the joined units (an i64). *)
let append_instructions ~allocate ~free =
  let s = 0 and x = 1 and site = 2 and sa = 3 and xa = 4 and sb = 5 and xb = 6 in
  let joined = 7 and made = 8 and old = 9 and units = 10 in
  let size bytes = Strings_runtime.block_size_instructions [ local_get bytes ] in
  let text local = [ local_get local; i32_const String_layout.text_offset; num I32_add ] in
  instructions [
    [ local_get s; num I32_wrap_i64; local_tee sa; load_word; local_tee sb;
      local_get x; num I32_wrap_i64; local_tee xa; load_word; local_tee xb; num I32_add; local_set joined ];
    [ local_get sa; load_units; local_get xa; load_units; num I64_add; local_set units ];
    (* In place: s is the site's block and its power of two holds both. *)
    [ local_get s; local_get site; num I64_eq ];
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
    [ local_get site; num I32_wrap_i64; local_tee old; if_; local_get old ];
    Strings_runtime.block_size_instructions [ local_get old; load_word ];
    [ call free; Wasm_instr.End ];
    [ local_get made; num I64_extend_i32_u; i64_const String_layout.tag_bits; num I64_or ];
  ]

(* pass_mark(): local 0 the heap's next address. *)
let pass_mark_instructions ~table ~heap =
  let at = 0 in
  instructions [
    [ i32_const (table + Memory_layout.floor_word); load_word; num I64_extend_i32_u; i64_const 32L; num I64_shl ];
    [ i32_const (table + Memory_layout.floor_word); global_get heap; local_tee at; store Memory_access.I32_store ~align:2 ~offset:0 ];
    [ local_get at; num I64_extend_i32_u; num I64_or ];
  ]

(* pass_end(mark), listing: the heap set back, the lists reset. *)
let pass_end_listing_instructions ~heap ~lists_reset =
  [ local_get 0; num I32_wrap_i64; global_set heap; local_get 0; num I32_wrap_i64; call lists_reset; local_get 0 ]

(* pass_end(mark), poisoning: [mark, heap) filled with 0xFF, 8 bytes at a
   time (both are multiples of 8, bump's), the mark moved to the heap's
   next address; local 1 the place, 2 the end. *)
let pass_end_poisoning_instructions ~heap =
  let mark = 0 and at = 1 and end_local = 2 in
  instructions [
    [ local_get mark; num I32_wrap_i64; local_set at; global_get heap; local_set end_local ];
    [ block; loop; local_get at; local_get end_local; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get at; i64_const (-1L); store Memory_access.I64_store ~align:3 ~offset:0;
      local_get at; i32_const 8; num I32_add; local_set at; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get mark; i64_const (-4294967296L); num I64_and; local_get end_local; num I64_extend_i32_u; num I64_or ];
  ]

(* pass_exit(mark): the floor put back. *)
let pass_exit_instructions ~table =
  [ i32_const (table + Memory_layout.floor_word); local_get 0; i64_const 32L; num I64_shr_u; num I32_wrap_i64;
    store Memory_access.I32_store ~align:2 ~offset:0 ]

(* The group's routines, given the block's allocate's, free's and
   lists_reset's function indexes, the free lists' table, the heap's
   global and free's body. *)
let routines ~allocate ~free ~lists_reset ~table ~heap ~(free_body : Strings_runtime.free_body) : Runtime_routine.t array =
  [| { signature = { parameters = [ I32 ]; results = [] }; locals = []; body = release_text_instructions ~free };
     { signature = { parameters = [ I32; I32 ]; results = [] }; locals = [ I32 ]; body = release_record_instructions ~free };
     { signature = { parameters = [ I64; I64; I64 ]; results = [ I64 ] };
       locals = [ I32; I32; I32; I32; I32; I32; I32; I64 ]; body = append_instructions ~allocate ~free };
     { signature = { parameters = []; results = [ I64 ] }; locals = [ I32 ]; body = pass_mark_instructions ~table ~heap };
     (match free_body with
      | Listing -> { signature = { parameters = [ I64 ]; results = [ I64 ] }; locals = [ I32; I32 ]; body = pass_end_listing_instructions ~heap ~lists_reset }
      | Poisoning -> { signature = { parameters = [ I64 ]; results = [ I64 ] }; locals = [ I32; I32 ]; body = pass_end_poisoning_instructions ~heap });
     { signature = { parameters = [ I64 ]; results = [] }; locals = []; body = pass_exit_instructions ~table } |]
