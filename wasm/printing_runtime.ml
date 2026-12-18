open Runtime_instr
open Numeric_op

let word_place = (2, 0)

let i32_store_word = let align, offset = word_place in store Memory_access.I32_store ~align ~offset
let i32_load_word = let align, offset = word_place in load Memory_access.I32_load ~align ~offset

let file_written ~area ~file ~wrote =
  let address = 0 and count = 1 in
  let iovec = i32_const area in
  let written = i32_const (area + Memory_layout.written_offset) in
  instructions [
    [ block; loop; local_get count; num I32_eqz; Wasm_instr.Br_if 1 ];
    [ iovec; local_get address; i32_store_word ];
    [ i32_const (area + Memory_layout.iovec_count_offset); local_get count; i32_store_word ];
    [ i32_const file; iovec; i32_const 1; written; call 0 ];
    [ if_; Wasm_instr.Unreachable; Wasm_instr.End ];
    [ written; i32_load_word; local_set wrote ];
    [ local_get address; local_get wrote; num I32_add; local_set address ];
    [ local_get count; local_get wrote; num I32_sub; local_set count;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

let number_printed_instructions ~write_all ~number_text ~area ~separator =
  let buffer = i32_const (area + Memory_layout.buffer_offset) in
  let minus_zero = i32_const (area + Memory_layout.minus_zero_offset) in
  instructions [
    [ local_get 0; num I64_reinterpret_f64; i64_const Int64.min_int; num I64_eq; if_ ];
    [ minus_zero; i32_const 2; call write_all; Wasm_instr.Else ];
    [ buffer; local_get 0; buffer; call number_text; call write_all; Wasm_instr.End ];
    [ i32_const separator; i32_const 1; call write_all ];
  ]

let boolean_printed_instructions ~write_all ~area ~separator =
  [ i32_const (area + Memory_layout.booleans_offset); local_get 0; i32_const 5; num I32_mul;
    num I32_add; i32_const 5; local_get 0; num I32_sub; call write_all;
    i32_const separator; i32_const 1; call write_all ]

let trap_instructions ~area ~number_text =
  let buffer = i32_const (area + Memory_layout.buffer_offset) in
  let written = file_written ~area ~file:2 ~wrote:6 in
  instructions [
    written;
    [ local_get 3; if_; buffer; local_get 2; buffer; call number_text; local_set 1; local_set 0 ];
    written;
    [ local_get 4; local_set 0; local_get 5; local_set 1 ];
    written;
    [ Wasm_instr.End ];
    [ i32_const (area + Memory_layout.newline_offset); local_set 0; i32_const 1; local_set 1 ];
    written;
    [ i32_const 1; call 1; Wasm_instr.Unreachable ];
  ]

type routines = {
  write_all : Runtime_routine.t;
  number_print : Runtime_routine.t;
  number_write : Runtime_routine.t;
  boolean_print : Runtime_routine.t;
  boolean_write : Runtime_routine.t;
  trap : Runtime_routine.t;
}

let routines ~area ~write_all ~number_text =
  let number separator : Runtime_routine.t = {
    signature = { parameters = [ F64 ]; results = [] };
    locals = [];
    body = number_printed_instructions ~write_all ~number_text ~area ~separator;
  } in
  let boolean separator : Runtime_routine.t = {
    signature = { parameters = [ I32 ]; results = [] };
    locals = [];
    body = boolean_printed_instructions ~write_all ~area ~separator;
  } in
  let newline = area + Memory_layout.newline_offset in
  let space = area + Memory_layout.space_offset in
  {
    write_all = { signature = { parameters = [ I32; I32 ]; results = [] }; locals = [ I32 ];
                  body = file_written ~area ~file:1 ~wrote:2 };
    number_print = number newline;
    number_write = number space;
    boolean_print = boolean newline;
    boolean_write = boolean space;
    trap = { signature = { parameters = [ I32; I32; F64; I32; I32; I32 ]; results = [] };
             locals = [ I32 ]; body = trap_instructions ~area ~number_text };
  }
