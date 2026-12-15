(* Shorthands the runtime's routines are written with, so a routine reads
   as its Roc does (wasm/roc's `LocalGet(0)` is [local_get 0]). Each makes
   one Wasm_instr.t; an index or a constant out of range stops at its
   index space's or constant's own check. *)

let local_get n = Wasm_instr.Local_get (Local_index.of_int n)
let local_set n = Wasm_instr.Local_set (Local_index.of_int n)
let local_tee n = Wasm_instr.Local_tee (Local_index.of_int n)
let global_get n = Wasm_instr.Global_get (Global_index.of_int n)
let global_set n = Wasm_instr.Global_set (Global_index.of_int n)
let call n = Wasm_instr.Call (Func_index.of_int n)

(* An i32.const of an int, wrapped to 32 bits as the Roc's to_i32_wrap. *)
let i32_const n = Wasm_instr.I32_const (Wasm_i32.of_int32 (Int32.of_int n))
let i64_const n = Wasm_instr.I64_const n
let f64_const x = Wasm_instr.F64_const x
let num op = Wasm_instr.Numeric op

(* The parts' instructions in order, one list: the Roc's `.concat` chains,
   walked without the stack (List.rev_append and fold_left are tail
   recursive, where (@) recurses once per item). *)
let instructions parts =
  List.rev (List.fold_left (fun reversed part -> List.rev_append part reversed) [] parts)

let block = Wasm_instr.Block Block_type.Empty
let loop = Wasm_instr.Loop Block_type.Empty
let if_ = Wasm_instr.If Block_type.Empty

(* A load or a store with the Roc's MemoryArgument: { align; offset }. *)
let load op ~align ~offset = Wasm_instr.Load (Memory_access.load op ~align ~offset)
let store op ~align ~offset = Wasm_instr.Store (Memory_access.store op ~align ~offset)
