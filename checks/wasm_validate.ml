(* The wasm encoder's modules for node (scripts/wasm_validate.shale): writes
   each module below into the folder it is given, as NAME.wasm, and a
   manifest.txt that checks/wasm_validate.mjs reads: a line
   `module NAME.wasm` for each module, which node validates and
   instantiates, and a line `call NAME.wasm EXPORT ARGS EXPECTED` (tab
   separated, ARGS comma separated) for each call node makes and holds to
   EXPECTED, as String() prints the answer; a line `validate NAME.wasm`
   for a module node only validates (the largest memory, 4 GiB). First it
   holds the bad builds below refused, before any byte is written. The modules: an empty one; two
   i32s added; a memory and a data segment; an import and an export; a loop
   with br_if, built by Code's labels; a call through a table; globals; the
   extensions (saturating truncation, memory.copy, memory.grow); every
   numeric instruction, load and store once; a name section; locals in
   groups. *)

open Wasm_backend
open Wasm_module

let func = Func_index.of_int
let type_index = Type_index.of_int
let local = Local_index.of_int
let i32 value = Wasm_i32.of_int32 (Int32.of_int value)
let memory_zero = Memory_index.of_int 0
let load_byte = Wasm_instr.Load (Memory_access.load I32_load8_u ~align:0 ~offset:0)

let code ?(locals = []) ?name index body =
  { code_type_index = type_index index; locals; body = Array.of_list body; code_name = name }

let export name index = { export_name = name; target = Function (func index) }

let empty_module = empty

let add_module = {
  empty with
  types = [ { parameters = [ I32; I32 ]; results = [ I32 ] } ];
  codes = [ code 0 [ Local_get (local 0); Local_get (local 1); Numeric I32_add ] ];
  exports = [ export "add" 0 ];
}

let memory_data_module = {
  empty with
  types = [ { parameters = []; results = [ I32 ] } ];
  codes = [ code 0 [ I32_const (i32 17); load_byte ] ];
  memories = [ Limits.memory ~min_pages:1 ];
  exports = [ export "second_byte" 0; { export_name = "memory"; target = Memory memory_zero } ];
  data_segments = [ { data_offset = i32 16; bytes = "ok" } ];
}

(* quad calls the host's twice twice: function 0 is the import. *)
let import_export_module = {
  empty with
  types = [ { parameters = [ I32 ]; results = [ I32 ] } ];
  function_imports = [ { module_name = "env"; name = "twice"; type_index = type_index 0 } ];
  codes = [ code 0 [ Local_get (local 0); Call (func 0); Call (func 0) ] ];
  exports = [ export "quad" 1 ];
}

(* sum(n), 1 to n, its loop built by labels. *)
let loop_module =
  let n = local 0 in
  let total = local 1 in
  let built = Code.create () in
  let exit = Code.block built Empty in
  let again = Code.loop built Empty in
  Code.add built (Local_get n);
  Code.add built (Numeric I32_eqz);
  Code.br_if built exit;
  Code.add built (Local_get total);
  Code.add built (Local_get n);
  Code.add built (Numeric I32_add);
  Code.add built (Local_set total);
  Code.add built (Local_get n);
  Code.add built (I32_const (i32 1));
  Code.add built (Numeric I32_sub);
  Code.add built (Local_set n);
  Code.br built again;
  Code.end_ built again;
  Code.end_ built exit;
  Code.add built (Local_get total);
  {
    empty with
    types = [ { parameters = [ I32 ]; results = [ I32 ] } ];
    codes = [ { code_type_index = type_index 0; locals = [ I32 ]; body = Code.instructions built; code_name = None } ];
    exports = [ export "sum" 0 ];
  }

let table_module = {
  empty with
  types = [ { parameters = []; results = [ I32 ] } ];
  codes = [ code 0 [ I32_const (i32 7) ];
            code 0 [ I32_const (i32 0); Call_indirect (type_index 0, Table_index.of_int 0) ] ];
  tables = [ Limits.table ~min_size:1 ];
  exports = [ export "through_table" 1 ];
  element_segments = [ { element_offset = i32 0; functions = [ func 0 ] } ];
}

let globals_module =
  let counter = Global_index.of_int 0 in
  {
    empty with
    types = [ { parameters = []; results = [ I64 ] } ];
    codes = [ code 0 [ Global_get counter; I64_const 1L; Numeric I64_add; Global_set counter; Global_get counter ] ];
    globals = [ { mutability = Mutable; initial_value = Initial_i64 (-1L) };
                { mutability = Constant; initial_value = Initial_f64 1.5 };
                { mutability = Constant; initial_value = Initial_i32 (i32 (-5)) } ];
    exports = [ export "bump" 0; { export_name = "half"; target = Global (Global_index.of_int 1) } ];
  }

let extensions_module = {
  empty with
  types = [ { parameters = [ F64 ]; results = [ I32 ] }; { parameters = []; results = [ I32 ] } ];
  codes = [ code 0 [ Local_get (local 0); Numeric I32_trunc_sat_f64_s ];
            code 1 [ I32_const (i32 32); I32_const (i32 16); I32_const (i32 2); Memory_copy;
                     I32_const (i32 33); load_byte ];
            code 1 [ I32_const (i32 1); Memory_grow; Drop; Memory_size ] ];
  memories = [ Limits.memory ~min_pages:1 ];
  exports = [ export "saturate" 0; export "copied" 1; export "grown" 2 ];
  data_segments = [ { data_offset = i32 16; bytes = "ok" } ];
}

(* A numeric instruction's operands' types and its answer's. *)
let numeric_signature (op : Numeric_op.t) : Value_type.t list * Value_type.t =
  match op with
  | I32_eqz | I32_clz | I32_ctz | I32_popcnt -> [ I32 ], I32
  | I32_eq | I32_ne | I32_lt_s | I32_lt_u | I32_gt_s | I32_gt_u | I32_le_s | I32_le_u | I32_ge_s | I32_ge_u
  | I32_add | I32_sub | I32_mul | I32_div_s | I32_div_u | I32_rem_s | I32_rem_u
  | I32_and | I32_or | I32_xor | I32_shl | I32_shr_s | I32_shr_u | I32_rotl | I32_rotr -> [ I32; I32 ], I32
  | I64_eqz -> [ I64 ], I32
  | I64_eq | I64_ne | I64_lt_s | I64_lt_u | I64_gt_s | I64_gt_u | I64_le_s | I64_le_u | I64_ge_s | I64_ge_u ->
    [ I64; I64 ], I32
  | I64_clz | I64_ctz | I64_popcnt -> [ I64 ], I64
  | I64_add | I64_sub | I64_mul | I64_div_s | I64_div_u | I64_rem_s | I64_rem_u
  | I64_and | I64_or | I64_xor | I64_shl | I64_shr_s | I64_shr_u | I64_rotl | I64_rotr -> [ I64; I64 ], I64
  | F64_eq | F64_ne | F64_lt | F64_gt | F64_le | F64_ge -> [ F64; F64 ], I32
  | F64_abs | F64_neg | F64_ceil | F64_floor | F64_trunc | F64_nearest | F64_sqrt -> [ F64 ], F64
  | F64_add | F64_sub | F64_mul | F64_div | F64_min | F64_max | F64_copysign -> [ F64; F64 ], F64
  | I32_wrap_i64 -> [ I64 ], I32
  | I32_trunc_f64_s | I32_trunc_f64_u | I32_trunc_sat_f64_s | I32_trunc_sat_f64_u -> [ F64 ], I32
  | I64_extend_i32_s | I64_extend_i32_u -> [ I32 ], I64
  | I64_trunc_f64_s | I64_trunc_f64_u | I64_trunc_sat_f64_s | I64_trunc_sat_f64_u -> [ F64 ], I64
  | F64_convert_i32_s | F64_convert_i32_u -> [ I32 ], F64
  | F64_convert_i64_s | F64_convert_i64_u -> [ I64 ], F64
  | I64_reinterpret_f64 -> [ F64 ], I64
  | F64_reinterpret_i64 -> [ I64 ], F64
  | F32_demote_f64 -> [ F64 ], F32
  | F64_promote_f32 -> [ F32 ], F64

(* Every numeric instruction, in Numeric_op's order. *)
let every_numeric : Numeric_op.t list = [
  I32_eqz; I32_eq; I32_ne; I32_lt_s; I32_lt_u; I32_gt_s; I32_gt_u; I32_le_s; I32_le_u; I32_ge_s; I32_ge_u;
  I64_eqz; I64_eq; I64_ne; I64_lt_s; I64_lt_u; I64_gt_s; I64_gt_u; I64_le_s; I64_le_u; I64_ge_s; I64_ge_u;
  F64_eq; F64_ne; F64_lt; F64_gt; F64_le; F64_ge;
  I32_clz; I32_ctz; I32_popcnt; I32_add; I32_sub; I32_mul; I32_div_s; I32_div_u; I32_rem_s; I32_rem_u;
  I32_and; I32_or; I32_xor; I32_shl; I32_shr_s; I32_shr_u; I32_rotl; I32_rotr;
  I64_clz; I64_ctz; I64_popcnt; I64_add; I64_sub; I64_mul; I64_div_s; I64_div_u; I64_rem_s; I64_rem_u;
  I64_and; I64_or; I64_xor; I64_shl; I64_shr_s; I64_shr_u; I64_rotl; I64_rotr;
  F64_abs; F64_neg; F64_ceil; F64_floor; F64_trunc; F64_nearest; F64_sqrt;
  F64_add; F64_sub; F64_mul; F64_div; F64_min; F64_max; F64_copysign;
  I32_wrap_i64; I32_trunc_f64_s; I32_trunc_f64_u; I64_extend_i32_s; I64_extend_i32_u;
  I64_trunc_f64_s; I64_trunc_f64_u; F64_convert_i32_s; F64_convert_i32_u; F64_convert_i64_s; F64_convert_i64_u;
  I64_reinterpret_f64; F64_reinterpret_i64; F32_demote_f64; F64_promote_f32;
  I32_trunc_sat_f64_s; I32_trunc_sat_f64_u; I64_trunc_sat_f64_s; I64_trunc_sat_f64_u;
]

(* A constant of [value_type]; an f32 is an f64 demoted. *)
let push_constant body (value_type : Value_type.t) =
  match value_type with
  | I32 -> Queue.add (Wasm_instr.I32_const (i32 1)) body
  | I64 -> Queue.add (Wasm_instr.I64_const 1L) body
  | F64 -> Queue.add (Wasm_instr.F64_const 1.0) body
  | F32 -> Queue.add (Wasm_instr.F64_const 1.0) body; Queue.add (Wasm_instr.Numeric F32_demote_f64) body

let queued body = Array.of_seq (Queue.to_seq body)

(* One function of every numeric instruction (operands pushed, the answer
   dropped), and one of every load, store, the rest of control and the
   variables, with a block whose type is a function type's index (a value
   in, a value out). Validated and instantiated, never called. *)
let every_instruction_module =
  let numeric = Queue.create () in
  List.iter (fun op ->
      let operands, _ = numeric_signature op in
      List.iter (push_constant numeric) operands;
      Queue.add (Wasm_instr.Numeric op) numeric;
      Queue.add Wasm_instr.Drop numeric)
    every_numeric;
  let load op ~align ~offset = Wasm_instr.Load (Memory_access.load op ~align ~offset) in
  let store op ~align ~offset = Wasm_instr.Store (Memory_access.store op ~align ~offset) in
  let rest : Wasm_instr.t list = [
    I32_const (i32 0); load I32_load ~align:2 ~offset:4; Drop;
    I32_const (i32 0); load I64_load ~align:3 ~offset:8; Drop;
    I32_const (i32 0); load F64_load ~align:3 ~offset:8; Drop;
    I32_const (i32 0); load I32_load8_u ~align:0 ~offset:0; Drop;
    I32_const (i32 0); load I64_load32_u ~align:2 ~offset:0; Drop;
    I32_const (i32 0); I32_const (i32 1); store I32_store ~align:2 ~offset:4;
    I32_const (i32 0); I64_const 1L; store I64_store ~align:3 ~offset:8;
    I32_const (i32 0); F64_const 1.0; store F64_store ~align:3 ~offset:8;
    I32_const (i32 0); I32_const (i32 1); store I32_store8 ~align:0 ~offset:0;
    I32_const (i32 0); load I64_load ~align:0 ~offset:0xFFFF_FFFF; Drop;
    I32_const (i32 5); Block (Type_index (type_index 1)); I32_const (i32 1); Numeric I32_add; End;
    Local_tee (local 0); Local_set (local 0);
    I32_const (i32 1); I32_const (i32 2); Local_get (local 0); Select; Drop;
    Block Empty; Block Empty; Local_get (local 0); Br_table ([| 0; 1 |], 0); End; End;
    Block (Value I32); I32_const (i32 3); End; Drop;
    Local_get (local 0); If (Value I32); I32_const (i32 1); Else; I32_const (i32 2); End; Drop;
    Global_get (Global_index.of_int 0); Global_set (Global_index.of_int 0);
    I32_const (i32 0); Call_indirect (type_index 0, Table_index.of_int 0);
    Call (func 0); Nop;
    Local_get (local 0); If Empty; Unreachable; End;
    Return;
  ] in
  {
    empty with
    types = [ { parameters = []; results = [] }; { parameters = [ I32 ]; results = [ I32 ] } ];
    codes = [ { (code 0 []) with body = queued numeric }; code ~locals:[ I32 ] 0 rest ];
    tables = [ Limits.table ~min_size:1 ];
    memories = [ Limits.memory ~min_pages:1 ];
    globals = [ { mutability = Mutable; initial_value = Initial_i32 (i32 0) } ];
  }

let named_module = {
  empty with
  types = [ { parameters = []; results = [ I32 ] } ];
  function_imports = [ { module_name = "env"; name = "seven"; type_index = type_index 0 } ];
  codes = [ code ~name:"f" 0 [ Call (func 0) ]; code ~name:"main" 0 [ Call (func 1) ]; code 0 [ I32_const (i32 0) ] ];
  exports = [ export "main" 2 ];
}

(* Locals in groups: i32 i32 f64 i32 past the parameter, three groups,
   each local used. grouped(x) is trunc(f64(2x + 3)) + 1. *)
let grouped_locals_module = {
  empty with
  types = [ { parameters = [ I32 ]; results = [ I32 ] } ];
  codes = [ code ~locals:[ I32; I32; F64; I32 ] 0
              [ Local_get (local 0); I32_const (i32 2); Numeric I32_mul; Local_set (local 1);
                Local_get (local 1); I32_const (i32 3); Numeric I32_add; Local_set (local 2);
                Local_get (local 2); Numeric F64_convert_i32_s; Local_set (local 3);
                Local_get (local 3); Numeric I32_trunc_sat_f64_s; I32_const (i32 1); Numeric I32_add; Local_set (local 4);
                Local_get (local 4) ] ];
  exports = [ export "grouped" 0 ];
}

(* The largest memory, 65536 pages (4 GiB): validated, never instantiated. *)
let largest_memory_module = { empty with memories = [ Limits.memory ~min_pages:Limits.largest_pages ] }

(* Each module, its file's name, and its calls: export, arguments,
   expected answer. *)
let modules = [
  "empty", empty_module, [];
  "add", add_module, [ "add", "2,3", "5"; "add", "2147483647,1", "-2147483648" ];
  "memory_data", memory_data_module, [ "second_byte", "", "107" ];
  "import_export", import_export_module, [ "quad", "5", "20" ];
  "loop_br_if", loop_module, [ "sum", "10", "55"; "sum", "0", "0" ];
  "table", table_module, [ "through_table", "", "7" ];
  "globals", globals_module, [ "bump", "", "0" ];
  "extensions", extensions_module,
  [ "saturate", "1e10", "2147483647"; "saturate", "NaN", "0"; "copied", "", "107"; "grown", "", "2" ];
  "every_instruction", every_instruction_module, [];
  "names", named_module, [ "main", "", "7" ];
  "grouped_locals", grouped_locals_module, [ "grouped", "5", "14" ];
]

(* The bad builds, each refused before any byte is written: what each
   would have made, and the build. *)
let bad_builds : (string * (unit -> unit)) list = [
  "an i32.load aligned to 8 bytes, which node refuses",
  (fun () -> ignore (Memory_access.load I32_load ~align:3 ~offset:0));
  "an i64.load of alignment 64, multi-memory's flag bit, which corrupts the body",
  (fun () -> ignore (Memory_access.load I64_load ~align:64 ~offset:0));
  "an i32.store8 aligned past a byte", (fun () -> ignore (Memory_access.store I32_store8 ~align:1 ~offset:0));
  "a load's offset past a u32", (fun () -> ignore (Memory_access.load I32_load ~align:0 ~offset:(1 lsl 32)));
  "a function index of 2^33, extra bits in its varint", (fun () -> ignore (Func_index.of_int (1 lsl 33)));
  "a table of 2^33 entries", (fun () -> ignore (Limits.table ~min_size:(1 lsl 33)));
  "a memory of 70000 pages, past 65536", (fun () -> ignore (Limits.memory ~min_pages:70000));
  "a u32 of 2^32 written", (fun () -> Leb.write_u32 (Buffer.create 8) (1 lsl 32));
  "a branch to another builder's label",
  (fun () ->
     let first = Code.create () in
     let second = Code.create () in
     let label = Code.block first Empty in
     ignore (Code.block second Empty);
     Code.br second label);
  "a name that isn't UTF-8", (fun () -> Encode.write_name (Buffer.create 8) "\xff");
]

(* [build] raises Invalid_argument. *)
let is_refused build : bool = match build () with () -> false | exception Invalid_argument _ -> true

let () =
  let missed = ref 0 in
  List.iter (fun (what, build) ->
      if not (is_refused build) then begin
        incr missed;
        Printf.printf "FAIL built, not refused: %s\n" what
      end)
    bad_builds;
  let count = List.length bad_builds in
  Printf.printf "refused %d of %d bad builds before encoding\n" (count - !missed) count;
  if !missed > 0 then exit 1;
  let folder = match Sys.argv with [| _; folder |] -> folder | _ -> prerr_endline "usage: wasm_validate FOLDER"; exit 2 in
  let manifest = open_out_bin (Filename.concat folder "manifest.txt") in
  List.iter (fun (name, wasm, calls) ->
      let file = name ^ ".wasm" in
      let out = open_out_bin (Filename.concat folder file) in
      output_string out (Encode.module_bytes wasm);
      close_out out;
      Printf.fprintf manifest "module\t%s\n" file;
      List.iter (fun (export_name, arguments, expected) ->
          Printf.fprintf manifest "call\t%s\t%s\t%s\t%s\n" file export_name arguments expected)
        calls)
    modules;
  let out = open_out_bin (Filename.concat folder "largest_memory.wasm") in
  output_string out (Encode.module_bytes largest_memory_module);
  close_out out;
  Printf.fprintf manifest "validate\tlargest_memory.wasm\n";
  close_out manifest;
  Printf.printf "wrote %d modules\n" (List.length modules + 1)
