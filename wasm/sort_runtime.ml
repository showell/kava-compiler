open Runtime_instr
open Numeric_op

let most_short_sorted = 64

let item_shift = 3

let load_items = Arrays_runtime.load_items
let load_low_word = Arrays_runtime.load_low_word

let item_access (item : Value_type.t) =
  match item with
  | I64 -> (load Memory_access.I64_load ~align:3 ~offset:0, store Memory_access.I64_store ~align:3 ~offset:0)
  | F64 -> (load Memory_access.F64_load ~align:3 ~offset:0, store Memory_access.F64_store ~align:3 ~offset:0)
  | I32 | F32 -> invalid_arg "Sort_runtime: items of 8 bytes only"

let item_passed ~(stored : Value_type.t) ~(passed : Value_type.t) =
  match stored, passed with
  | F64, I64 -> [ num I64_trunc_f64_s ]
  | _ when stored = passed -> []
  | _ -> invalid_arg "Sort_runtime: an item passed as a type it can't be"

let answer_below_zero (answer : Value_type.t) =
  match answer with
  | F64 -> [ f64_const 0.0; num F64_lt ]
  | I64 -> [ i64_const 0L; num I64_lt_s ]
  | I32 | F32 -> invalid_arg "Sort_runtime: a comparator answers a number or an integer"

let address ~base index = instructions [ [ local_get base ]; index; [ i32_const item_shift; num I32_shl; num I32_add ] ]

let before ~comparator ~answer ~passing a b = instructions [ a; passing; b; passing; [ call comparator ]; answer_below_zero answer ]

let plus_one x = [ local_get x; i32_const 1; num I32_add; local_set x ]

let sort_instructions ~comparator ~merge ~allocate ~free ~stored ~passed ~answer =
  let array = 0 and record = 1 and items = 2 and n = 3 and run = 4 and descending = 5 and start = 6 in
  let left = 7 and right = 8 and middle = 9 and scratch = 10 and size = 11 and pivot = 12 and held = 13 in
  let load_item, store_item = item_access stored in
  let read index = instructions [ address ~base:items index; [ load_item ] ] in
  let before = before ~comparator ~answer ~passing:(item_passed ~stored ~passed) in
  instructions [
    [ local_get array; num I32_wrap_i64; local_tee record; load_items; local_set items;
      local_get record; load_low_word Memory_layout.record_length_offset; local_set n ];
    [ local_get n; i32_const 2; num I32_lt_u; if_; Wasm_instr.Return; Wasm_instr.End ];
    before (read [ i32_const 1 ]) (read [ i32_const 0 ]);
    [ local_set descending; i32_const 2; local_set run ];
    [ block; loop; local_get run; local_get n; num I32_ge_u; Wasm_instr.Br_if 1 ];
    before (read [ local_get run ]) (read [ local_get run; i32_const 1; num I32_sub ]);
    [ local_get descending; num I32_xor; Wasm_instr.Br_if 1 ];
    plus_one run;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get descending; if_; i32_const 0; local_set left; local_get run; i32_const 1; num I32_sub; local_set right ];
    [ block; loop; local_get left; local_get right; num I32_ge_u; Wasm_instr.Br_if 1 ];
    read [ local_get left ];
    [ local_set held ];
    address ~base:items [ local_get left ];
    read [ local_get right ];
    [ store_item ];
    address ~base:items [ local_get right ];
    [ local_get held; store_item ];
    plus_one left;
    [ local_get right; i32_const 1; num I32_sub; local_set right ];
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
    [ local_get n; i32_const most_short_sorted; num I32_lt_u; if_; local_get run; local_set start ];
    [ block; loop; local_get start; local_get n; num I32_ge_u; Wasm_instr.Br_if 1 ];
    read [ local_get start ];
    [ local_set pivot; i32_const 0; local_set left; local_get start; local_set right ];
    [ block; loop; local_get left; local_get right; num I32_ge_u; Wasm_instr.Br_if 1 ];
    [ local_get left; local_get right; local_get left; num I32_sub; i32_const 1; num I32_shr_u; num I32_add; local_set middle ];
    before [ local_get pivot ] (read [ local_get middle ]);
    [ if_; local_get middle; local_set right; Wasm_instr.Else; local_get middle; i32_const 1; num I32_add; local_set left; Wasm_instr.End ];
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    address ~base:items [ local_get left; i32_const 1; num I32_add ];
    address ~base:items [ local_get left ];
    [ local_get start; local_get left; num I32_sub; i32_const item_shift; num I32_shl; Wasm_instr.Memory_copy ];
    address ~base:items [ local_get left ];
    [ local_get pivot; store_item ];
    plus_one start;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get run; local_get n; num I32_ge_u; if_; Wasm_instr.Return; Wasm_instr.End ];
    [ i32_const 1; i32_const Strings_runtime.word_bits; local_get n; i32_const 1; num I32_shr_u; i32_const item_shift; num I32_shl;
      i32_const 1; num I32_sub; num I32_clz; num I32_sub; num I32_shl; local_tee size; call allocate; local_set scratch ];
    [ local_get items; local_get scratch; i32_const 0; local_get n; call merge ];
    (match free with
     | Some free -> [ local_get scratch; i64_const 0L; store Memory_access.I64_store ~align:3 ~offset:0; local_get scratch; local_get size; call free ]
     | None -> []);
  ]

let merge_instructions ~comparator ~merge ~stored ~passed ~answer =
  let items = 0 and scratch = 1 and low = 2 and high = 3 and middle = 4 and i = 5 and j = 6 and k = 7 and lower = 8 in
  let load_item, store_item = item_access stored in
  instructions [
    [ local_get high; local_get low; num I32_sub; i32_const 2; num I32_lt_u; if_; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get low; local_get high; local_get low; num I32_sub; i32_const 1; num I32_shr_u; num I32_add; local_set middle ];
    [ local_get items; local_get scratch; local_get low; local_get middle; call merge ];
    [ local_get items; local_get scratch; local_get middle; local_get high; call merge ];
    [ local_get middle; local_get low; num I32_sub; local_set lower ];
    [ local_get scratch ];
    address ~base:items [ local_get low ];
    [ local_get lower; i32_const item_shift; num I32_shl; Wasm_instr.Memory_copy ];
    [ i32_const 0; local_set i; local_get middle; local_set j; local_get low; local_set k ];
    [ block; loop; local_get i; local_get lower; num I32_ge_u; Wasm_instr.Br_if 1 ];
    [ local_get j; local_get high; num I32_ge_u; if_ ];
    address ~base:items [ local_get k ];
    address ~base:scratch [ local_get i ];
    [ local_get lower; local_get i; num I32_sub; i32_const item_shift; num I32_shl; Wasm_instr.Memory_copy; Wasm_instr.Br 2; Wasm_instr.End ];
    before ~comparator ~answer ~passing:(item_passed ~stored ~passed)
      (instructions [ address ~base:items [ local_get j ]; [ load_item ] ])
      (instructions [ address ~base:scratch [ local_get i ]; [ load_item ] ]);
    [ if_ ];
    address ~base:items [ local_get k ];
    address ~base:items [ local_get j ];
    [ load_item; store_item ];
    plus_one j;
    [ Wasm_instr.Else ];
    address ~base:items [ local_get k ];
    address ~base:scratch [ local_get i ];
    [ load_item; store_item ];
    plus_one i;
    [ Wasm_instr.End ];
    plus_one k;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

let routines ~comparator ~merge ~allocate ~free ~(stored : Value_type.t) ~(passed : Value_type.t) ~(answer : Value_type.t) : Runtime_routine.t * Runtime_routine.t =
  let sort : Runtime_routine.t =
    { signature = { parameters = [ I64 ]; results = [] };
      locals = List.init 13 (fun k -> if k < 11 then Value_type.I32 else stored);
      body = sort_instructions ~comparator ~merge ~allocate ~free ~stored ~passed ~answer }
  in
  let merged : Runtime_routine.t =
    { signature = { parameters = [ I32; I32; I32; I32 ]; results = [] };
      locals = List.init 5 (fun _ -> Value_type.I32);
      body = merge_instructions ~comparator ~merge ~stored ~passed ~answer }
  in
  (sort, merged)
