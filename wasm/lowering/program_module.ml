(* A read kava program to a wasm module's bytes (the wasm design's 3.1):
   Lower_refusals' check, then Lower over `_start` (the top-level program)
   and each top-level function, then the runtime block after them, as
   Runtime numbers it.

   The module: imports wasi_snapshot_preview1's fd_write (function 0),
   proc_exit (1), args_sizes_get (2) and args_get (3), all four in every
   module, so every index is one fixed fact (no pre-pass, no renumbering;
   an unused import costs a few bytes); `_start` is function 4
   (Lower.start_index), the top-level functions follow in written order,
   then Runtime.count routines from the block's first, then Arguments'
   two (each a stub where unused), then String_reads' group where a code
   calls one. Memory 0 holds the text constants from
   Memory_layout.data_start, then the runtime's area, 8-aligned. Global 0
   is the heap's next address (the runtime's), global 1 process.argv's
   array once made, the program's top-level bindings from 2. Exports:
   `_start` and `memory`. *)

open Wasm_module

let aligned_8 n = (n + 7) land lnot 7

let zero_of_kind (kind : Value_kind.t) =
  match kind with
  | F64 -> Initial_f64 0.0
  | I64 | Text_boxed | Array_boxed _ | Object_boxed _ -> Initial_i64 0L
  | Boolean_i32 -> Initial_i32 (Wasm_i32.of_int32 0l)

(* The module, with its trap census's counts (Lower_traps). *)
let module_of_read ~file (read : Kava_program.read) : (Wasm_module.t * Lower_traps.counts, Lower_refusals.refusal) result =
  let facts = Program_facts.of_read read in
  match Lower_refusals.check facts read.compilers_tree read.program_traps with
  | Error refusal -> Error refusal
  | Ok () ->
      let tokens = read.typed.ruled.owned.reader.tokens in
      let census = Lower_traps.census_of_traps ~messages:(Trap_texts.messages ~file tokens) read.program_traps in
      let shared = Lower.shared_of_facts facts ~census in
      let start = Lower.start shared read.compilers_tree in
      let functions = Long_lists.map (Lower.top_function shared) facts.function_order in
      let names =
        "_start" :: Long_lists.map (fun (f : Program_facts.top_function) -> f.definition.name) facts.function_order
      in
      let counts = Lower_traps.counted census in
      let first = shared.runtime_first in
      let area = aligned_8 (Memory_layout.data_start + Buffer.length shared.constants) in
      let calls = Hashtbl.fold (fun index () calls -> index :: calls) shared.runtime_calls [] in
      (* A module that calls a string, array or object routine has the
         heap: Strings' routines, the free lists and the scratch string in
         the area, the heap's global from the area's end. The program's
         values are never freed (the frees are W8's, the design's 3.7), so
         the heap only grows, but an array's or an object's growth frees
         the block it leaves, as the Roc's does in a module with no
         exports (the W6 plan's Q1): the runtime's own fact, which no
         value outlives. *)
      let uses : Arguments_runtime.uses = { arguments = shared.arguments_called; numbers = shared.number_text_at <> None } in
      let heap = uses.arguments || shared.reads_called || List.exists (fun index -> index >= first && index < first + Runtime.own_offset) calls in
      let block = Runtime.block ~first ~area ~heap ~frees:true ~calls:(List.sort compare calls) in
      (* Each function type interned once, in first-met order. *)
      let type_indexes = Hashtbl.create 16 in
      let types = ref [] in
      let type_index (signature : function_type) =
        match Hashtbl.find_opt type_indexes signature with
        | Some index -> Type_index.of_int index
        | None ->
            let index = Hashtbl.length type_indexes in
            Hashtbl.replace type_indexes signature index;
            types := signature :: !types;
            Type_index.of_int index
      in
      let fd_write = type_index { parameters = [ I32; I32; I32; I32 ]; results = [ I32 ] } in
      let exit_type = type_index { parameters = [ I32 ]; results = [] } in
      let args_type = type_index { parameters = [ I32; I32 ]; results = [ I32 ] } in
      let import name type_index = { module_name = "wasi_snapshot_preview1"; name; type_index } in
      let lowered_codes =
        Long_lists.map
          (fun ((lowered : Lower.lowered), name) ->
            { code_type_index = type_index { parameters = lowered.parameters; results = lowered.results };
              locals = lowered.locals; body = lowered.body; code_name = Some name })
          (Long_lists.combine (start :: functions) names)
      in
      let runtime_codes =
        List.init Runtime.count (fun offset ->
            let routine = Runtime_routine.module_routine block.routines.(offset) in
            { code_type_index = type_index routine.signature; locals = routine.locals;
              body = Array.of_list routine.body; code_name = Some Runtime.routine_names.(offset) })
      in
      (* Arguments' two, after the block, in every module: each its body
         where the program uses it, else its stub. *)
      let arguments_codes =
        Long_lists.mapi
          (fun index chosen ->
            let routine = Runtime_routine.module_routine chosen in
            let wanted = if index = Arguments_runtime.array_routine then uses.arguments else uses.numbers in
            let routine = Runtime_routine.module_routine (Runtime_routine.chosen ~wanted routine) in
            { code_type_index = type_index routine.signature; locals = routine.locals;
              body = Array.of_list routine.body; code_name = Some Arguments_runtime.names.(index) })
          (Runtime.arguments ~first ~uses:{ arguments = true; numbers = true } ~sizes_import:2 ~values_import:3
             ~global:Lower.arguments_global ~number_text_at:(Option.value ~default:0 shared.number_text_at))
      in
      (* String_reads' group, after Arguments', only where a code calls one. *)
      let read_codes =
        if not shared.reads_called then []
        else
          Array.to_list
            (Array.mapi
               (fun index (routine : Runtime_routine.t) ->
                 { code_type_index = type_index routine.signature; locals = routine.locals;
                   body = Array.of_list routine.body; code_name = Some String_reads.names.(index) })
               (Runtime.reads ~first))
      in
      let heap_start = Initial_i32 (Wasm_i32.of_int32 (Int32.of_int (area + block.area_length))) in
      let program_globals =
        Long_lists.map (fun kind -> { mutability = Mutable; initial_value = zero_of_kind kind }) (List.rev shared.global_kinds)
      in
      let constants = Buffer.contents shared.constants in
      Ok
        ({ empty with
          types = List.rev !types;
          function_imports =
            [ import "fd_write" fd_write; import "proc_exit" exit_type; import "args_sizes_get" args_type;
              import "args_get" args_type ];
          codes = Long_lists.append lowered_codes (Long_lists.append runtime_codes (Long_lists.append arguments_codes read_codes));
          memories = [ Limits.memory ~min_pages:1 ];
          globals =
            { mutability = Mutable; initial_value = heap_start }
            :: { mutability = Mutable; initial_value = Initial_i64 0L }
            :: program_globals;
          exports =
            [ { export_name = "_start"; target = Function (Func_index.of_int Lower.start_index) };
              { export_name = "memory"; target = Memory (Memory_index.of_int 0) } ];
          data_segments =
            Long_lists.append
              (if constants = "" then []
               else [ { data_offset = Wasm_i32.of_int32 (Int32.of_int Memory_layout.data_start); bytes = constants } ])
              [ { data_offset = Wasm_i32.of_int32 (Int32.of_int area);
                  bytes = Runtime.area_bytes ~heap ~table_kept:block.flags.number_text_kept } ];
        }, counts)

(* What compiling a program's text gives: the module's bytes with its
   census and the count of the traps inside its expects (which the census
   doesn't hold: expects aren't compiled), kava's refusal (its text), or
   the lowering's "not compiled yet". *)
type compiled_module = { bytes : string; census : Lower_traps.counts; expect_traps : int }

type outcome = Compiled of compiled_module | Kava_refused of string | Lowering_refused of Lower_refusals.refusal

let compiled ~file text =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) ->
      Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
  | Ok read -> (
      match module_of_read ~file read with
      | Ok (m, census) -> Compiled { bytes = Encode.module_bytes m; census; expect_traps = List.length read.expect_traps }
      | Error refusal -> Lowering_refused refusal)
