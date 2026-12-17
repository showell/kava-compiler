(* The runtime's sort (city's F4): a sort's two routines for one comparator,
   the comparator called directly. Ours, not a port: node over the strip
   and kava's VM hold what they do (oracles/wasm/extra/sort-*.kava).

   kava defines a sort as the VM's algorithm (vm/vm.ml sort_as_v8_effect
   and merge_sorted_effect; docs/LANGUAGE.md), followed comparison for
   comparison, so a comparator that traps traps at the VM's comparison:
   the leading run (descending when comparing the second item with the
   first answers below 0, the run extended while each next pair keeps its
   direction, a descending run reversed); then, below most_short_sorted
   items, a binary insertion of every item after the run (V8's own, so
   exact against node for any comparator); at most_short_sorted or more,
   unless the run is the whole array, a top-down merge sort of the whole
   array, the lower half (count / 2) first, a merge taking the upper item
   only when comparing it with the lower answers below 0. Only an answer
   below 0 is read, as V8 reads it: 0, -0 and NaN keep the order. Stable.

   sort(array) sorts the boxed array in place; merge(items, scratch, low,
   high) sorts items low to high (i32 places), the lower half copied to
   the scratch block to merge from. The scratch is one block, the least
   power of two holding count / 2 items, asked of allocate once a sort and
   given back to free before it returns, in a module that frees ([free]
   Some); a module with exports frees nothing, so each sort there leaves
   its block (Program_module says why such a module frees nothing). Items
   are 8 bytes, a boxed value, an i64 or a double ([stored], moved as it
   is), each passed to the comparator as its parameters' type ([passed]:
   an i32[]'s doubles as i64s, exact); the comparator answers an f64 or an
   i64 ([answer]). *)

open Runtime_instr
open Numeric_op

(* The VM's own bound (vm/vm.ml most_short_sorted): below it, binary
   insertion. *)
let most_short_sorted = 64

let item_shift = 3

let load_items = Arrays_runtime.load_items
let load_low_word = Arrays_runtime.load_low_word

let item_access (item : Value_type.t) =
  match item with
  | I64 -> (load Memory_access.I64_load ~align:3 ~offset:0, store Memory_access.I64_store ~align:3 ~offset:0)
  | F64 -> (load Memory_access.F64_load ~align:3 ~offset:0, store Memory_access.F64_store ~align:3 ~offset:0)
  | I32 | F32 -> invalid_arg "Sort_runtime: items of 8 bytes only"

(* The item a load left on the stack, as the comparator takes it: an
   i32[]'s double as its i64 (whole and inside ±2^31, so exact). *)
let item_passed ~(stored : Value_type.t) ~(passed : Value_type.t) =
  match stored, passed with
  | F64, I64 -> [ num I64_trunc_f64_s ]
  | _ when stored = passed -> []
  | _ -> invalid_arg "Sort_runtime: an item passed as a type it can't be"

(* 1 when the answer on the stack is below 0 (NaN is not). *)
let answer_below_zero (answer : Value_type.t) =
  match answer with
  | F64 -> [ f64_const 0.0; num F64_lt ]
  | I64 -> [ i64_const 0L; num I64_lt_s ]
  | I32 | F32 -> invalid_arg "Sort_runtime: a comparator answers a number or an integer"

(* The address of item [index] (the i32 instructions) of the items at [base]. *)
let address ~base index = instructions [ [ local_get base ]; index; [ i32_const item_shift; num I32_shl; num I32_add ] ]

(* 1 when [a] goes before [b]: the comparator called with them answers below 0. *)
let before ~comparator ~answer ~passing a b = instructions [ a; passing; b; passing; [ call comparator ]; answer_below_zero answer ]

let plus_one x = [ local_get x; i32_const 1; num I32_add; local_set x ]

(* sort(array): the leading run, then insertion or the merge sort. *)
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
    (* The leading run, its direction set by its first pair. *)
    before (read [ i32_const 1 ]) (read [ i32_const 0 ]);
    [ local_set descending; i32_const 2; local_set run ];
    [ block; loop; local_get run; local_get n; num I32_ge_u; Wasm_instr.Br_if 1 ];
    before (read [ local_get run ]) (read [ local_get run; i32_const 1; num I32_sub ]);
    [ local_get descending; num I32_xor; Wasm_instr.Br_if 1 ];
    plus_one run;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    (* A descending run reversed in place. *)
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
    (* Below most_short_sorted items: each item after the run inserted by
       a binary search of the sorted part before it. *)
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
    (* most_short_sorted or more: the merge sort, unless the run is all. *)
    [ local_get run; local_get n; num I32_ge_u; if_; Wasm_instr.Return; Wasm_instr.End ];
    [ i32_const 1; i32_const Strings_runtime.word_bits; local_get n; i32_const 1; num I32_shr_u; i32_const item_shift; num I32_shl;
      i32_const 1; num I32_sub; num I32_clz; num I32_sub; num I32_shl; local_tee size; call allocate; local_set scratch ];
    [ local_get items; local_get scratch; i32_const 0; local_get n; call merge ];
    (* The scratch's first word zeroed before its free: the items merged
       through it may leave all-ones bytes there, which the poisoned free
       reads as a block freed already. *)
    (match free with
     | Some free -> [ local_get scratch; i64_const 0L; store Memory_access.I64_store ~align:3 ~offset:0; local_get scratch; local_get size; call free ]
     | None -> []);
  ]

(* merge(items, scratch, low, high): the two halves sorted, then merged. *)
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
    (* The lower half used up: the upper's rest is in place. *)
    [ block; loop; local_get i; local_get lower; num I32_ge_u; Wasm_instr.Br_if 1 ];
    (* The upper half used up: the lower's rest copied after. *)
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

(* The two routines for the comparator at function index [comparator]:
   sort, then merge (at [merge], the index after sort's). *)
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
