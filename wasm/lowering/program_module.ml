open Wasm_module

let aligned_8 n = (n + 7) land lnot 7

let zero_of_kind (kind : Value_kind.t) =
  match kind with
  | Number -> Initial_f64 0.0
  | Integer | Text | Array _ | Object _ | Map _ | Set _ -> Initial_i64 0L
  | Boolean -> Initial_i32 (Wasm_i32.of_int32 0l)

let module_of_read ~file ~exports ~keep ~free_body (read : Kava_program.read) : (Wasm_module.t * Trap_census.counts * string list, Lower_refusals.refusal) result =
  let read = Comparators.lifted read in
  let facts = Program_facts.of_read ~exports ~keep read in
  let exported = Program_facts.is_exported facts in
  match
    Result.bind
      (Result.bind (Lower_refusals.check facts read.compilers_tree read.program_traps) (fun () -> Lower_exports.check facts))
      (fun () -> Lower_exports.page_checked read facts)
  with
  | Error refusal -> Error refusal
  | Ok trapped_appends ->
      let values = Value_records.of_program read facts in
      let frees : Lower.frees option =
        if exported then None
        else
          let escapes = Escapes.of_program read facts ~answers:(Value_records.escapes_answers values) in
          let owned = Owned_frees.of_program read facts escapes in
          let scalars = Scalar_sites.of_program ~is_owner:(Owned_frees.is_owner owned) ~counted:true read facts escapes in
          let passes = Pass_reset.proved_loops read facts escapes scalars in
          let counts =
            String_counts.of_program read facts ~escapes ~in_reset_pass:(Pass_reset.is_in_proved_loop passes) ~scalar_replaced:(Scalar_sites.is_replaced_site scalars)
              ~owned ~answers:(Value_records.escapes_answers values) ~is_constant_text:Constant_texts.is_constant ~keeps_slots:true
          in
          Some { escapes; liveness = Liveness.of_program read facts escapes; passes; scalars; owned; counts }
      in
      let inlining =
        Wasm_inlining.decided facts read.compilers_tree ~values ~frees:(Option.map (fun (f : Lower.frees) -> (f.escapes, f.passes, f.scalars)) frees)
          ~owner_functions:(match frees with Some f -> Owned_frees.owner_functions f.owned | None -> [])
      in
      let { Proved_checks.arrays; ranges; products = _; census } = Proved_checks.of_program ~file ~calls:(Inlining.call_graph inlining) facts read in
      let unrolled =
        Unrolled_loops.of_program ~arrays ~inlining
          ~frees:(Option.map (fun (f : Lower.frees) -> (f.escapes, f.liveness, f.passes, f.scalars)) frees)
          read.compilers_tree.statements
      in
      let wrapped = Wrapped_remainders.of_program facts ranges read.compilers_tree.statements in
      let shared = Lower.shared_of_facts facts ~census ~frees ~inlining ~unrolled ~values ~wrapped ~trapped_appends in
      let start = Lower.start shared read.compilers_tree in
      let functions = Long_lists.mapi (fun order f -> Lower.top_function shared ~order f) facts.function_order in
      let sort_codes =
        Long_lists.concat_map
          (fun binding ->
            let f = snd (Program_facts.Binding_table.find facts.functions binding) in
            let passed =
              match Program_facts.parameter_kinds f with
              | Some kind :: _ -> Kind_value_type.of_kind kind
              | _ -> invalid_arg "Program_module: a comparator with no item kind"
            in
            let stored =
              match Option.bind (Program_facts.Binding_table.find_opt facts.comparator_parameters (Binding.nth f.definition.base 0)) Item_layout.of_item with
              | Some (Doubles | Integer_doubles) -> Value_type.F64
              | Some (Words | Values) -> Value_type.I64
              | Some Bytes | None -> invalid_arg "Program_module: a comparator's items of no 8-byte layout"
            in
            let answer =
              match Program_facts.result_kind facts binding with
              | Some kind -> Kind_value_type.of_kind kind
              | None -> invalid_arg "Program_module: a comparator with no answer kind"
            in
            let allocate = shared.runtime_first + Runtime.allocate_routine and free = shared.runtime_first + Runtime.free_routine in
            Hashtbl.replace shared.runtime_calls allocate ();
            if not exported then Hashtbl.replace shared.runtime_calls free ();
            let sort_at = Lower.sort_index shared binding in
            let sort, merged =
              Sort_runtime.routines ~comparator:(Lower.function_index shared binding) ~merge:(sort_at + 1) ~allocate
                ~free:(if exported then None else Some free) ~stored ~passed ~answer
            in
            let lowered (routine : Runtime_routine.t) : Lower.lowered =
              { parameters = routine.signature.parameters; results = routine.signature.results; locals = routine.locals; body = Array.of_list routine.body }
            in
            [ (lowered sort, f.definition.name ^ " sort routine"); (lowered merged, f.definition.name ^ " merge routine") ])
          facts.comparator_order
      in
      let names =
        Lower_exports.start_name :: Long_lists.map (fun (f : Program_facts.top_function) -> f.definition.name) facts.function_order
      in
      let maps_present : bool = Array.exists Fun.id shared.maps_called in
      let array_methods_present : bool = shared.array_methods_called || maps_present in
      let methods_present : bool = shared.methods_called || array_methods_present in
      let reads_present : bool = shared.reads_called || methods_present in
      let first_wrapper =
        Lower.groups_first shared
        + (if reads_present then Array.length String_reads.names else 0)
        + (if methods_present then String_methods.count else 0)
        + (if array_methods_present then Array_methods.count else 0)
        + (if maps_present then Maps_runtime.count else 0)
      in
      let boundary = Lower_exports.boundary shared ~file facts ~start_index:shared.start_index ~functions ~first_wrapper in
      let counts = Trap_census.counted census in
      let first = shared.runtime_first in
      let plan_table =
        if not shared.owned_release then 0
        else begin
          let pad = (4 - (Buffer.length shared.constants mod 4)) mod 4 in
          Buffer.add_string shared.constants (String.make pad '\000');
          let table = Memory_layout.data_start + Buffer.length shared.constants in
          let count = shared.plan_count in
          let words = List.init count (fun id -> Hashtbl.find shared.plan_words id) in
          let addresses, _ =
            List.fold_left (fun (acc, at) w -> (at :: acc, at + (4 * List.length w))) ([], table + (4 * count)) words
          in
          let word w = let b = Bytes.create 4 in Bytes.set_int32_le b 0 (Int32.of_int w); Bytes.to_string b in
          List.iter (fun a -> Buffer.add_string shared.constants (word a)) (List.rev addresses);
          List.iter (fun w -> List.iter (fun x -> Buffer.add_string shared.constants (word x)) w) words;
          table
        end
      in
      let area = aligned_8 (Memory_layout.data_start + Buffer.length shared.constants) in
      let calls = Hashtbl.fold (fun index () calls -> index :: calls) shared.runtime_calls [] in
      let uses : Arguments_runtime.uses = { arguments = shared.arguments_called; numbers = shared.number_text_at <> None } in
      let heap = uses.arguments || shared.reads_called || List.exists (fun index -> index >= first && index < first + Runtime.own_offset) calls in
      let block = Runtime.block ~first ~area ~heap ~frees:(not exported) ~free_body ~calls:(List.sort compare calls) in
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
      let function_imports =
        Long_lists.map
          (fun (i : Module_imports.import) -> { module_name = "wasi_snapshot_preview1"; name = i.name; type_index = type_index i.signature })
          (Module_imports.imports ~exported)
      in
      let as_codes =
        Long_lists.map (fun ((lowered : Lower.lowered), name) ->
            { code_type_index = type_index { parameters = lowered.parameters; results = lowered.results };
              locals = lowered.locals; body = lowered.body; code_name = Some name })
      in
      let program = Long_lists.append (Long_lists.combine (start :: functions) names) sort_codes in
      let lowered_codes = as_codes program in
      let runtime_codes =
        List.init Runtime.count (fun offset ->
            let routine = Runtime_routine.module_routine block.routines.(offset) in
            { code_type_index = type_index routine.signature; locals = routine.locals;
              body = Array.of_list routine.body; code_name = Some Runtime.routine_names.(offset) })
      in
      let arguments_codes =
        Long_lists.mapi
          (fun index chosen ->
            let routine = Runtime_routine.module_routine chosen in
            let wanted = if index = Arguments_runtime.array_routine then uses.arguments else uses.numbers in
            let routine = Runtime_routine.module_routine (Runtime_routine.chosen ~wanted routine) in
            { code_type_index = type_index routine.signature; locals = routine.locals;
              body = Array.of_list routine.body; code_name = Some Arguments_runtime.names.(index) })
          (Runtime.arguments ~first ~uses:{ arguments = true; numbers = true } ~sizes_import:Module_imports.sizes_import ~values_import:Module_imports.values_import
             ~global:Lower.arguments_global ~number_text_at:(Option.value ~default:0 shared.number_text_at))
      in
      if shared.owned_release then shared.frees_called.(Frees_runtime.text_dropped_routine) <- true;
      let frees_codes =
        Array.to_list
          (Array.mapi
             (fun index routine ->
               let routine = Runtime_routine.module_routine (Runtime_routine.chosen ~wanted:shared.frees_called.(index) routine) in
               { code_type_index = type_index routine.signature; locals = routine.locals;
                 body = Array.of_list routine.body; code_name = Some Frees_runtime.names.(index) })
             (Frees_runtime.routines ~first:(Lower.frees_first shared) ~allocate:(first + Runtime.allocate_routine) ~free:(first + Runtime.free_routine)
                ~lists_reset:(first + Runtime.lists_reset_routine)
                ~table:(area + Memory_layout.free_lists_offset ~table_kept:block.flags.number_text_kept)
                ~heap:Runtime.heap_global ~heap_start:(area + block.area_length) ~free_body))
      in
      let release_codes =
        if not shared.owned_release then []
        else
          Array.to_list
            (Array.mapi
               (fun index (routine : Runtime_routine.t) ->
                 { code_type_index = type_index routine.signature; locals = routine.locals;
                   body = Array.of_list routine.body; code_name = Some Owned_release.names.(index) })
               (Owned_release.routines ~free:(first + Runtime.free_routine)
                  ~text_dropped:(Lower.frees_first shared + Frees_runtime.text_dropped_routine) ~table:plan_table))
      in
      let frees_codes = Long_lists.append frees_codes release_codes in
      let read_codes =
        if not reads_present then []
        else
          Array.to_list
            (Array.mapi
               (fun index (routine : Runtime_routine.t) ->
                 let routine = Runtime_routine.module_routine (Runtime_routine.chosen ~wanted:shared.reads_called routine) in
                 { code_type_index = type_index routine.signature; locals = routine.locals;
                   body = Array.of_list routine.body; code_name = Some String_reads.names.(index) })
               (Runtime.reads ~first))
      in
      let method_codes =
        if not methods_present then []
        else
          Array.to_list
            (Array.mapi
               (fun index (routine : Runtime_routine.t) ->
                 let routine = Runtime_routine.module_routine (Runtime_routine.chosen ~wanted:shared.methods_called routine) in
                 { code_type_index = type_index routine.signature; locals = routine.locals;
                   body = Array.of_list routine.body; code_name = Some String_methods.names.(index) })
               (String_methods.routines ~allocate:(first + Runtime.allocate_routine)
                  ~trap:(first + Runtime.own_offset + Runtime.trap_routine)
                  ~new_array:(first + Runtime.arrays_offset + Runtime.new_array_routine)
                  ~value_push:(first + Runtime.arrays_offset + Runtime.value_push_routine)))
      in
      let array_method_codes =
        if not array_methods_present then []
        else
          Array.to_list
            (Array.mapi
               (fun index (routine : Runtime_routine.t) ->
                 let routine = Runtime_routine.module_routine (Runtime_routine.chosen ~wanted:shared.array_methods_called routine) in
                 { code_type_index = type_index routine.signature; locals = routine.locals;
                   body = Array.of_list routine.body; code_name = Some Array_methods.names.(index) })
               (Array_methods.routines ~new_array:(first + Runtime.arrays_offset + Runtime.new_array_routine)
                  ~reserve:(first + Runtime.arrays_offset + Runtime.reserve_routine)))
      in
      let map_codes =
        if not maps_present then []
        else
          let reached = Maps_runtime.reached shared.maps_called in
          let calls : Maps_runtime.calls =
            { first = Lower.maps_first shared; allocate = first + Runtime.allocate_routine;
              free = (if exported then Arrays_runtime.Kept else Arrays_runtime.Freeing (first + Runtime.free_routine));
              equal = first + Runtime.equal_routine; high_product = first + Runtime.own_offset + Runtime.high_product_routine;
              text_dropped = Lower.frees_first shared + Frees_runtime.text_dropped_routine }
          in
          Array.to_list
            (Array.mapi
               (fun index routine ->
                 let routine = Runtime_routine.module_routine (Runtime_routine.chosen ~wanted:reached.(index) routine) in
                 { code_type_index = type_index routine.signature; locals = routine.locals;
                   body = Array.of_list routine.body; code_name = Some Maps_runtime.names.(index) })
               (Maps_runtime.routines calls))
      in
      let method_codes = Long_lists.append method_codes (Long_lists.append array_method_codes map_codes) in
      if first_wrapper <> shared.start_index + 1 + List.length functions + List.length sort_codes + List.length runtime_codes + List.length arguments_codes + List.length frees_codes + List.length read_codes + List.length method_codes
      then failwith "lowering bug: the export wrappers' first index is not past every other code";
      let wrapper_codes =
        Long_lists.map
          (fun (name, (lowered : Lower.lowered)) ->
            { code_type_index = type_index { parameters = lowered.parameters; results = lowered.results };
              locals = lowered.locals; body = lowered.body; code_name = Some (name ^ "_exported") })
          boundary.wrappers
      in
      let lowered_codes, added_codes =
        if exported then (lowered_codes, [])
        else
          let others = Long_lists.append runtime_codes (Long_lists.append arguments_codes (Long_lists.append frees_codes (Long_lists.append read_codes method_codes))) in
          let first_added = shared.start_index + List.length lowered_codes + List.length others + List.length wrapper_codes in
          let taken = List.filter_map (fun (c : code) -> c.code_name) others in
          let o = Outlining.outlined ~start_index:shared.start_index ~first_added ~taken program in
          (as_codes o.functions, as_codes o.added)
      in
      let heap_start = Initial_i32 (Wasm_i32.of_int32 (Int32.of_int (area + block.area_length))) in
      let program_globals =
        Long_lists.map (fun kind -> { mutability = Mutable; initial_value = zero_of_kind kind }) (List.rev shared.global_kinds)
      in
      let constants = Buffer.contents shared.constants in
      Ok
        ({ empty with
          types = List.rev !types;
          function_imports;
          codes =
            Long_lists.append lowered_codes
              (Long_lists.append runtime_codes
                 (Long_lists.append arguments_codes (Long_lists.append frees_codes (Long_lists.append read_codes (Long_lists.append method_codes (Long_lists.append wrapper_codes added_codes))))));
          memories = [ Limits.memory ~min_pages:1 ];
          globals =
            { mutability = Mutable; initial_value = heap_start }
            :: { mutability = Mutable; initial_value = Initial_i64 0L }
            :: program_globals;
          exports = Lower_exports.section ~start_index:shared.start_index boundary;
          data_segments =
            Long_lists.append
              (if constants = "" then []
               else [ { data_offset = Wasm_i32.of_int32 (Int32.of_int Memory_layout.data_start); bytes = constants } ])
              [ { data_offset = Wasm_i32.of_int32 (Int32.of_int area);
                  bytes = Runtime.area_bytes ~heap ~table_kept:block.flags.number_text_kept } ];
        }, counts, boundary.integer_answers)

type compiled_module = {
  wasm : Wasm_module.t;
  bytes : string;
  census : Trap_census.counts;
  expect_traps : int;
  integer_answers : string list;
  read : Kava_program.read;
}

type outcome = Compiled of compiled_module | Kava_refused of string | Lowering_refused of Lower_refusals.refusal

let compiled ~file ~exports ~keep ~free_body text =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) ->
      Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
  | Ok read -> (
      match module_of_read ~file ~exports ~keep ~free_body read with
      | Ok (m, census, integer_answers) ->
          Compiled { wasm = m; bytes = Encode.module_bytes m; census; expect_traps = List.length read.expect_traps; integer_answers; read }
      | Error refusal -> Lowering_refused refusal)

let analysed ~file ~exports ~keep text =
  match Kava_program.read ~file text with
  | Error (refusal : Refusal.t) -> Error ("kava refused: " ^ refusal.why)
  | Ok read -> (
      let read = Comparators.lifted read in
      let facts = Program_facts.of_read ~exports ~keep read in
      match Result.bind (Lower_refusals.check facts read.compilers_tree read.program_traps) (fun () -> Lower_exports.check facts) with
      | Error refusal -> Error refusal.what
      | Ok () -> Ok (read, facts, Escapes.of_program read facts ~answers:(Value_records.escapes_answers (Value_records.of_program read facts))))
