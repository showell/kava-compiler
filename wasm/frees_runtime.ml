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
   local never set, is skipped: a constant is never released. *)

open Runtime_instr
open Numeric_op

(* The group's order, and its names, for the name section. *)
let release_text_routine = 0
let release_record_routine = 1
let names = [| "release_text"; "release_record" |]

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

(* The group's routines, given the block's free's function index. *)
let routines ~free : Runtime_routine.t array =
  [| { signature = { parameters = [ I32 ]; results = [] }; locals = []; body = release_text_instructions ~free };
     { signature = { parameters = [ I32; I32 ]; results = [] }; locals = [ I32 ]; body = release_record_instructions ~free } |]
