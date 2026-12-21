open Ast

module B = Program_facts.Binding_table

type frees = { escapes : Escapes.t; liveness : Liveness.t; passes : Pass_reset.t; scalars : Scalar_sites.t; owned : Owned_frees.t; counts : String_counts.t }

type plan_family = Deep | Shallow | Texts_only

type shared = {
  facts : Program_facts.t;
  start_index : int;
  runtime_first : int;
  globals : (int * Value_kind.t) B.t;
  mutable global_kinds : Value_kind.t list;
  mutable global_count : int;
  constants : Buffer.t;
  constant_addresses : (string, int) Hashtbl.t;
  string_addresses : (string, int) Hashtbl.t;
  runtime_calls : (int, unit) Hashtbl.t;
  mutable reads_called : bool;
  mutable methods_called : bool;
  mutable array_methods_called : bool;
  maps_called : bool array;
  mutable arguments_called : bool;
  mutable number_text_at : int option;
  census : Trap_census.census;
  frees : frees option;
  frees_called : bool array;
  released_sites : (string, int * Escapes.form) Hashtbl.t;
  boxed_kinds : (int, Value_kind.t) Hashtbl.t;
  inlining : Inlining.t;
  unrolled : Unrolled_loops.t;
  values : Value_records.t;
  wrapped : Wrapped_remainders.t;
  trapped_appends : unit Program_facts.Write_table.t;
  mutable frame_flag : int option;
  owned_release : bool;
  plans : (Value_kind.t * plan_family, int) Hashtbl.t;
  plan_words : (int, int list) Hashtbl.t;
  mutable plan_count : int;
}

let arguments_global = 1
let first_program_global = 2

let arguments_count = Array.length Arguments_runtime.names

let function_index (shared : shared) binding =
  match B.find_opt shared.facts.functions binding with
  | Some (order, _) -> shared.start_index + 1 + order
  | None -> invalid_arg "Lower: a call of no top-level function"

let sort_index (shared : shared) binding =
  match B.find_opt shared.facts.comparators binding with
  | Some order -> shared.start_index + 1 + List.length shared.facts.function_order + (2 * order)
  | None -> invalid_arg "Lower: a sort of no lifted comparator"

let shared_of_facts facts ~census ~frees ~inlining ~unrolled ~values ~wrapped ~trapped_appends =
  let start_index = Module_imports.start_index ~exported:(Program_facts.is_exported facts) in
  {
    facts;
    census;
    start_index;
    runtime_first = start_index + 1 + List.length facts.Program_facts.function_order + (2 * List.length facts.comparator_order);
    globals = B.create 16;
    global_kinds = [];
    global_count = 0;
    constants = Buffer.create 64;
    constant_addresses = Hashtbl.create 16;
    string_addresses = Hashtbl.create 16;
    runtime_calls = Hashtbl.create 8;
    reads_called = false;
    methods_called = false;
    array_methods_called = false;
    maps_called = Array.make Maps_runtime.count false;
    arguments_called = false;
    number_text_at = None;
    frees;
    inlining;
    unrolled;
    values;
    wrapped;
    trapped_appends =
      (let stores = Program_facts.Write_table.create 8 in
       List.iter (fun store -> Program_facts.Write_table.replace stores store ()) trapped_appends;
       stores);
    frame_flag = None;
    owned_release = (match frees with Some f -> f.owned.owners <> [] || String_counts.needs_plans f.counts | None -> false);
    plans = Hashtbl.create 8;
    plan_words = Hashtbl.create 8;
    plan_count = 0;
    boxed_kinds =
      (let kinds = Hashtbl.create 8 in
       Option.iter
         (fun (frees : frees) ->
           List.iter
             (fun (e, kind) -> Option.iter (fun n -> Hashtbl.replace kinds n kind) (Escapes.site_index frees.escapes e))
             (Value_records.boxed_values values))
         frees;
       kinds);
    frees_called = Array.make Frees_runtime.count false;
    released_sites =
      (let by_owner = Hashtbl.create 16 in
       Option.iter
         (fun (frees : frees) ->
           List.iteri
             (fun n (s : Escapes.site) ->
               if
                 String_counts.is_slotted_site frees.counts ~in_reset_pass:(Pass_reset.is_in_proved_loop frees.passes)
                   ~scalar_replaced:(Scalar_sites.is_replaced_site frees.scalars) ~owned:frees.owned n s
               then
                 Hashtbl.add by_owner s.owner (n, s.form))
             (Escapes.sites frees.escapes))
         frees;
       by_owner);
  }

let constant_address shared text =
  match Hashtbl.find_opt shared.constant_addresses text with
  | Some address -> address
  | None ->
      let address = Memory_layout.data_start + Buffer.length shared.constants in
      Buffer.add_string shared.constants text;
      Hashtbl.replace shared.constant_addresses text address;
      address

let string_constant_address shared text =
  match Hashtbl.find_opt shared.string_addresses text with
  | Some address -> address
  | None ->
      let pad = (8 - (Buffer.length shared.constants mod 8)) mod 8 in
      Buffer.add_string shared.constants (String.make pad '\000');
      let address = Memory_layout.data_start + Buffer.length shared.constants in
      Buffer.add_string shared.constants (String_layout.laid_out text);
      Hashtbl.replace shared.string_addresses text address;
      address

let string_constant_bits shared text = String_layout.boxed_bits (string_constant_address shared text)

type loop_labels = { exit_label : Code.Label.t; continue_label : Code.Label.t option; labels : int list; scope_depth : int }

type return_to = Function_end | Copy_end of { exit : Code.Label.t option; kind : Value_kind.t option; slots : (int * Value_kind.t) list option }

type counter = { step : write; divisor : Binding.t; magnitude : int; remainder : int }

type scoped = Owner of Binding.t | Counted_text of int

type context = {
  shared : shared;
  code : Code.t;
  locals : (int * Value_kind.t) B.t;
  mutable next_local : int;
  mutable local_types : Value_type.t list;
  mutable loops : loop_labels list;
  result : Value_kind.t option;
  is_start : bool;
  slots : (int, int) Hashtbl.t;
  previous : (int, int) Hashtbl.t;
  mutable freeable_now : int list;
  mutable marks : int list;
  mutable moved : int list;
  mutable released : (int * int * Escapes.form) list;
  fields : (int * string, int) Hashtbl.t;
  mutable return_to : return_to;
  constants : Constant_bindings.carried;
  proved_items : int Loop_spans.Access_table.t;
  mutable unrolled_copies : int;
  flat : (int * Value_kind.t) list B.t;
  flat_result : Value_kind.t list option;
  mutable inline_context : Inlining.context;
  mutable counters : counter list;
  mutable owner_scopes : scoped list list;
  mutable temporaries : int list;
  mutable copy_depth : int;
  walk_holds : Walk_holds.t;
}

let add ctx instruction = Code.add ctx.code instruction

let copy_answered ctx what (answered : bool) =
  match ctx.return_to with
  | Copy_end _ when answered -> invalid_arg ("Lower: " ^ what ^ " answered inside an inlined copy")
  | _ when answered && ctx.unrolled_copies > 0 -> invalid_arg ("Lower: " ^ what ^ " answered inside an unrolled for-of's copy")
  | _ -> ()
let numeric ctx op = add ctx (Wasm_instr.Numeric op)
let i32_const ctx n = add ctx (Wasm_instr.I32_const (Wasm_i32.of_int32 (Int32.of_int n)))

let runtime_call ctx offset =
  let index = ctx.shared.runtime_first + offset in
  Hashtbl.replace ctx.shared.runtime_calls index ();
  add ctx (Wasm_instr.Call (Func_index.of_int index))

let own_routine offset = Runtime.own_offset + offset

let frees_first shared = shared.runtime_first + Runtime.count + arguments_count

let frees_call ctx index =
  ctx.shared.frees_called.(index) <- true;
  if index = Frees_runtime.append_routine then ctx.shared.frees_called.(Frees_runtime.text_dropped_routine) <- true;
  if index = Frees_runtime.texts_shared_routine then ctx.shared.frees_called.(Frees_runtime.text_shared_routine) <- true;
  add ctx (Wasm_instr.Call (Func_index.of_int (frees_first ctx.shared + index)))

let release_first shared = frees_first shared + Frees_runtime.count
let groups_first shared = release_first shared + if shared.owned_release then Owned_release.count else 0

let read_call ctx index =
  ctx.shared.reads_called <- true;
  add ctx (Wasm_instr.Call (Func_index.of_int (groups_first ctx.shared + index)))

let method_call ctx index =
  ctx.shared.reads_called <- true;
  ctx.shared.methods_called <- true;
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + own_routine Runtime.trap_routine) ();
  add ctx (Wasm_instr.Call (Func_index.of_int (groups_first ctx.shared + Array.length String_reads.names + index)))

let array_method_call ctx index =
  ctx.shared.reads_called <- true;
  ctx.shared.methods_called <- true;
  ctx.shared.array_methods_called <- true;
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + own_routine Runtime.trap_routine) ();
  add ctx
    (Wasm_instr.Call
       (Func_index.of_int
          (groups_first ctx.shared + Array.length String_reads.names + String_methods.count + index)))

let maps_first shared = groups_first shared + Array.length String_reads.names + String_methods.count + Array_methods.count

let maps_call ctx offset =
  ctx.shared.maps_called.(offset) <- true;
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + Runtime.allocate_routine) ();
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + Runtime.own_offset + Runtime.high_product_routine) ();
  add ctx (Wasm_instr.Call (Func_index.of_int (maps_first ctx.shared + offset)))

let arguments_call ctx index =
  add ctx (Wasm_instr.Call (Func_index.of_int (ctx.shared.runtime_first + Runtime.count + index)))

let string_constant ctx text = add ctx (Wasm_instr.I64_const (string_constant_bits ctx.shared text))

let array_call ctx offset = runtime_call ctx (Runtime.arrays_offset + offset)

let new_typed_local ctx value_type =
  let index = ctx.next_local in
  ctx.next_local <- index + 1;
  ctx.local_types <- value_type :: ctx.local_types;
  index

let new_local ctx kind = new_typed_local ctx (Kind_value_type.of_kind kind)

let emitter ctx : Lower_traps.emitter =
  {
    code = ctx.code;
    temporary = new_typed_local ctx;
    text_address = constant_address ctx.shared;
    trap_index =
      (fun () ->
        let index = ctx.shared.runtime_first + own_routine Runtime.trap_routine in
        Hashtbl.replace ctx.shared.runtime_calls index ();
        index);
  }

let trap_found ctx position ~is_wanted = Trap_census.found ctx.shared.census position ~is_wanted

let kept_recorded ctx position =
  match trap_found ctx position ~is_wanted:(function Trap.Kept _ -> true | _ -> false) with
  | Some trap -> Trap_census.kept ctx.shared.census trap
  | None -> ()

let read_constant ctx binding = Constant_bindings.constant ctx.shared.facts.constant_bindings ctx.constants binding

let constant_kind ctx binding = Option.map (fun (c : Constant_bindings.constant) -> c.kind) (read_constant ctx binding)

let is_proved_read ctx (e : expression) : bool = Loop_spans.Access_table.mem ctx.proved_items (Read e)

let binding_kind_known ctx binding =
  match Program_facts.binding_kind ctx.shared.facts binding with
  | Some kind -> kind
  | None -> invalid_arg "Lower: a binding with no kind"

type place = Local_place of int * Value_kind.t | Global_place of int * Value_kind.t

let is_global_binding ctx binding : bool =
  (not (B.mem ctx.locals binding))
  && B.mem ctx.shared.facts.top_level binding
  &&
  let is_start_own : bool =
    match ctx.shared.frees with
    | Some frees -> ctx.is_start && not (Escapes.is_named_by_a_function frees.escapes binding)
    | None -> false
  in
  not is_start_own

let is_stepped_trap (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Stepped _, _) -> true | _ -> false

let place_of_binding ctx binding =
  if Value_records.is_flat_binding ctx.shared.values binding then invalid_arg "Lower: a flat binding read as one value";
  match B.find_opt ctx.locals binding with
  | Some (index, kind) -> Local_place (index, kind)
  | None ->
      if is_global_binding ctx binding then (
        match B.find_opt ctx.shared.globals binding with
        | Some (index, kind) -> Global_place (index, kind)
        | None ->
            let kind = binding_kind_known ctx binding in
            let index = first_program_global + ctx.shared.global_count in
            ctx.shared.global_kinds <- kind :: ctx.shared.global_kinds;
            ctx.shared.global_count <- ctx.shared.global_count + 1;
            B.replace ctx.shared.globals binding (index, kind);
            Global_place (index, kind))
      else
        let kind = binding_kind_known ctx binding in
        let index = new_local ctx kind in
        B.replace ctx.locals binding (index, kind);
        Local_place (index, kind)

let place_kind = function Local_place (_, k) | Global_place (_, k) -> k

let place_read ctx = function
  | Local_place (i, _) -> add ctx (Wasm_instr.Local_get (Local_index.of_int i))
  | Global_place (i, _) -> add ctx (Wasm_instr.Global_get (Global_index.of_int i))

let place_written ctx = function
  | Local_place (i, _) -> add ctx (Wasm_instr.Local_set (Local_index.of_int i))
  | Global_place (i, _) -> add ctx (Wasm_instr.Global_set (Global_index.of_int i))

let slot_binding = function Local { binding; _ } -> binding | _ -> invalid_arg "Lower: a name with no local slot"

let number_or = function Some k -> k | None -> Value_kind.Number

let truth ctx kind =
  match (kind : Value_kind.t) with
  | Boolean -> ()
  | Text ->
      runtime_call ctx Runtime.length_routine;
      add ctx (Wasm_instr.F64_const 0.0);
      numeric ctx Numeric_op.F64_gt
  | Integer -> add ctx (Wasm_instr.I64_const 0L); numeric ctx Numeric_op.I64_ne
  | Array _ | Object _ | Map _ | Set _ -> add ctx Wasm_instr.Drop; i32_const ctx 1
  | Number ->
      let x = new_local ctx Value_kind.Number in
      add ctx (Wasm_instr.Local_tee (Local_index.of_int x));
      add ctx (Wasm_instr.F64_const 0.0);
      numeric ctx Numeric_op.F64_ne;
      add ctx (Wasm_instr.Local_get (Local_index.of_int x));
      add ctx (Wasm_instr.Local_get (Local_index.of_int x));
      numeric ctx Numeric_op.F64_eq;
      numeric ctx Numeric_op.I32_and

let arithmetic (kind : Value_kind.t) operator : Numeric_op.t option =
  match kind, operator with
  | Number, Add -> Some F64_add | Number, Subtract -> Some F64_sub | Number, Multiply -> Some F64_mul
  | Number, Divide -> Some F64_div
  | Integer, Add -> Some I64_add | Integer, Subtract -> Some I64_sub | Integer, Multiply -> Some I64_mul
  | Integer, Remainder -> Some I64_rem_s
  | _ -> None

let comparison (kind : Value_kind.t) operator : Numeric_op.t =
  match kind, operator with
  | Number, Strict_equal -> F64_eq | Number, Strict_not_equal -> F64_ne | Number, Less -> F64_lt
  | Number, Less_or_equal -> F64_le | Number, Greater -> F64_gt | Number, Greater_or_equal -> F64_ge
  | Integer, Strict_equal -> I64_eq | Integer, Strict_not_equal -> I64_ne | Integer, Less -> I64_lt_s
  | Integer, Less_or_equal -> I64_le_s | Integer, Greater -> I64_gt_s | Integer, Greater_or_equal -> I64_ge_s
  | Boolean, Strict_equal -> I32_eq | Boolean, Strict_not_equal -> I32_ne
  | Boolean, Less -> I32_lt_u | Boolean, Less_or_equal -> I32_le_u
  | Boolean, Greater -> I32_gt_u | Boolean, Greater_or_equal -> I32_ge_u
  | (Array _ | Object _ | Map _ | Set _), Strict_equal -> I64_eq | (Array _ | Object _ | Map _ | Set _), Strict_not_equal -> I64_ne
  | _ -> invalid_arg "Lower: not a comparison"

let bitwise ctx operator =
  numeric ctx Numeric_op.I32_wrap_i64;
  let b = new_typed_local ctx Value_type.I32 in
  add ctx (Wasm_instr.Local_set (Local_index.of_int b));
  numeric ctx Numeric_op.I32_wrap_i64;
  add ctx (Wasm_instr.Local_get (Local_index.of_int b));
  numeric ctx
    (match operator with
     | Bit_and -> Numeric_op.I32_and | Bit_or -> Numeric_op.I32_or | Bit_exclusive_or -> Numeric_op.I32_xor
     | Shift_left -> Numeric_op.I32_shl | Shift_right -> Numeric_op.I32_shr_s
     | Shift_right_unsigned -> Numeric_op.I32_shr_u
     | _ -> invalid_arg "Lower: not a bitwise operator");
  numeric ctx (if operator = Shift_right_unsigned then Numeric_op.I64_extend_i32_u else Numeric_op.I64_extend_i32_s)

let is_carried_constant ctx (e : expression) : bool =
  match e with
  | Name (_, Local { binding; _ }, _) -> (
      match Option.bind (read_constant ctx binding) Constant_bindings.number with Some (_, value) -> Float.is_integer value | None -> false)
  | _ -> false

let binary_applied ~(divisor : expression option) ctx (kind : Value_kind.t) operator ~position ~is_wanted =
  if Node_kinds.is_bitwise operator then bitwise ctx operator
  else
  let constant_divisor : bool = match divisor with Some e -> is_carried_constant ctx e | None -> false in
  match (match kind with Integer -> trap_found ctx position ~is_wanted | _ -> None) with
  | Some trap when not (Trap_census.is_written ctx.shared.census trap (Some operator)) ->
      Lower_traps.elided ~constant_divisor (emitter ctx) ctx.shared.census trap operator
  | Some trap -> Lower_traps.binary_checked ~constant_divisor (emitter ctx) ctx.shared.census trap operator
  | None ->
  match arithmetic kind operator with
  | Some op -> numeric ctx op
  | None -> (
      match kind, operator with
      | Number, Remainder -> runtime_call ctx (own_routine Runtime.remainder_routine)
      | _ -> invalid_arg "Lower: an operator Lower_refusals refuses")

type piece = Piece_text of int | Piece_number of int

let local_set ctx n = add ctx (Wasm_instr.Local_set (Local_index.of_int n))
let local_get ctx n = add ctx (Wasm_instr.Local_get (Local_index.of_int n))

let piece_made ctx (kind : Value_kind.t) =
  match kind with
  | Text -> let l = new_local ctx Value_kind.Text in local_set ctx l; Piece_text l
  | Number -> let l = new_local ctx Value_kind.Number in local_set ctx l; Piece_number l
  | Integer ->
      numeric ctx Numeric_op.F64_convert_i64_s;
      let l = new_local ctx Value_kind.Number in local_set ctx l; Piece_number l
  | Boolean ->
      let b = new_local ctx Value_kind.Boolean in
      local_set ctx b;
      string_constant ctx "true";
      string_constant ctx "false";
      local_get ctx b;
      add ctx Wasm_instr.Select;
      let l = new_local ctx Value_kind.Text in local_set ctx l; Piece_text l
  | Array _ | Object _ | Map _ | Set _ -> invalid_arg "Lower: an array or an object joined to a string"

let local_get_piece ctx = function Piece_text l | Piece_number l -> local_get ctx l

let pieces_joined ctx left right ~after =
  match left, right with
  | Piece_text a, Piece_text b ->
      local_get ctx a; local_get ctx b;
      if after = "" then runtime_call ctx Runtime.concat_routine
      else (string_constant ctx after; runtime_call ctx Runtime.concat3_routine)
  | Piece_text a, Piece_number x ->
      local_get ctx x; local_get ctx a; string_constant ctx after; runtime_call ctx Runtime.number_joined_routine
  | Piece_number x, Piece_text b ->
      if after <> "" then invalid_arg "Lower: a number then a string then a constant";
      local_get ctx x; string_constant ctx ""; local_get ctx b; runtime_call ctx Runtime.number_joined_routine
  | Piece_number _, Piece_number _ -> invalid_arg "Lower: a string joined of two numbers"

let text_compared ctx (operator : binary_operator) =
  match operator with
  | Strict_equal -> runtime_call ctx Runtime.equal_routine
  | Strict_not_equal -> runtime_call ctx Runtime.equal_routine; numeric ctx Numeric_op.I32_eqz
  | Less | Less_or_equal | Greater | Greater_or_equal ->
      runtime_call ctx Runtime.compare_routine;
      i32_const ctx 0;
      numeric ctx
        (match operator with
         | Less -> Numeric_op.I32_lt_s | Less_or_equal -> Numeric_op.I32_le_s
         | Greater -> Numeric_op.I32_gt_s | _ -> Numeric_op.I32_ge_s)
  | _ -> invalid_arg "Lower: not a string comparison"

let array_kind facts receiver =
  match Node_kinds.natural facts receiver with
  | Some (Value_kind.Array _ as kind) -> kind
  | _ -> invalid_arg "Lower: an array access of no array"

let item_shape (kind : Value_kind.t) =
  match kind with Array item -> item | _ -> invalid_arg "Lower: the items of no array"

let item_layout kind =
  match Item_layout.of_item (item_shape kind) with
  | Some layout -> layout
  | None -> invalid_arg "Lower: an array Lower_refusals refuses"

let item_kind kind =
  match Value_kind.of_shape (item_shape kind) with
  | Some k -> k
  | None -> invalid_arg "Lower: an item of no kind"

let record_load ctx op ~align ~offset = add ctx (Wasm_instr.Load (Memory_access.load op ~align ~offset))

let array_length ctx =
  numeric ctx Numeric_op.I32_wrap_i64;
  record_load ctx Memory_access.I64_load ~align:3 ~offset:Memory_layout.record_length_offset

type item_index = First_item | Index_i64 of int | Index_i32 of int

let item_address_shifted ?items ctx ~array ~index shift =
  (match items with
   | Some l -> local_get ctx l
   | None ->
       local_get ctx array;
       numeric ctx Numeric_op.I32_wrap_i64;
       record_load ctx Memory_access.I32_load ~align:2 ~offset:Memory_layout.record_items_offset);
  let shifted () =
    if shift > 0 then (i32_const ctx shift; numeric ctx Numeric_op.I32_shl);
    numeric ctx Numeric_op.I32_add
  in
  match index with
  | First_item -> ()
  | Index_i64 i -> local_get ctx i; numeric ctx Numeric_op.I32_wrap_i64; shifted ()
  | Index_i32 i -> local_get ctx i; shifted ()

let item_address ?items ctx ~array ~index layout = item_address_shifted ?items ctx ~array ~index (Item_layout.shift layout)

let item_loaded ctx layout ~offset =
  add ctx (Wasm_instr.Load (Item_layout.load layout ~offset));
  if layout = Item_layout.Integer_doubles then numeric ctx Numeric_op.I64_trunc_sat_f64_s

let object_fields (kind : Value_kind.t) =
  match kind with Object fields -> fields | _ -> invalid_arg "Lower: the fields of no object"

let field_kind kind key =
  match Option.bind (List.assoc_opt key (object_fields kind)) Value_kind.of_shape with
  | Some k -> k
  | None -> invalid_arg ("Lower: no field " ^ key)

let field_offset ctx kind key =
  (Record_layout.index ctx.shared.facts.records (object_fields kind) key * Memory_layout.entry_bytes) + 8

let entries_address ctx o =
  local_get ctx o;
  numeric ctx Numeric_op.I32_wrap_i64;
  record_load ctx Memory_access.I32_load ~align:2 ~offset:Memory_layout.record_items_offset

let field_loaded ctx (kind : Value_kind.t) ~offset =
  let op, align =
    match kind with
    | Number -> (Memory_access.F64_load, 3)
    | Boolean -> (Memory_access.I32_load, 2)
    | Integer | Text | Array _ | Object _ | Map _ | Set _ -> (Memory_access.I64_load, 3)
  in
  record_load ctx op ~align ~offset

let field_stored ctx (kind : Value_kind.t) ~offset =
  let op, align =
    match kind with
    | Number -> (Memory_access.F64_store, 3)
    | Boolean -> (Memory_access.I32_store, 2)
    | Integer | Text | Array _ | Object _ | Map _ | Set _ -> (Memory_access.I64_store, 3)
  in
  add ctx (Wasm_instr.Store (Memory_access.store op ~align ~offset))

let site_local table ctx n =
  match Hashtbl.find_opt table n with
  | Some l -> l
  | None -> let l = new_typed_local ctx Value_type.I64 in Hashtbl.replace table n l; l

let rec site_kept ctx (e : expression) = match ctx.shared.frees with None -> () | Some frees -> site_number_kept ctx (Escapes.site_index frees.escapes e)

and write_site_kept ctx (w : write) = match ctx.shared.frees with None -> () | Some frees -> site_number_kept ctx (Escapes.write_site_index frees.escapes w)

and site_number_kept ctx (site : int option) =
  match ctx.shared.frees with
  | None -> ()
  | Some frees -> (
      copy_answered ctx "Escapes.site_index" (site <> None);
      match site with
      | Some n when List.mem n ctx.moved ->
          let slot = site_local ctx.slots ctx n in
          add ctx (Wasm_instr.Local_get (Local_index.of_int slot));
          add ctx (Wasm_instr.Local_set (Local_index.of_int (site_local ctx.previous ctx n)));
          add ctx (Wasm_instr.Local_tee (Local_index.of_int slot))
      | Some n -> (
          match Hashtbl.find_opt ctx.slots n with
          | Some slot ->
              (match Escapes.site_of_index frees.escapes n with
               | site when String_counts.is_text_form site.form && String_counts.is_slot_dropping frees.counts n ->
                   add ctx (Wasm_instr.Local_get (Local_index.of_int slot));
                   add ctx (Wasm_instr.Numeric Numeric_op.I32_wrap_i64);
                   ctx.shared.frees_called.(Frees_runtime.text_dropped_routine) <- true;
                   add ctx (Wasm_instr.Call (Func_index.of_int (frees_first ctx.shared + Frees_runtime.text_dropped_routine)))
               | _ -> ());
              add ctx (Wasm_instr.Local_tee (Local_index.of_int slot))
          | None -> ())
      | None -> ())

let rec nested_released ctx o kind =
  List.iter
    (fun name ->
      let field = field_kind kind name in
      if Value_records.is_value_kind ctx.shared.values (Some field) then begin
        entries_address ctx o;
        field_loaded ctx field ~offset:(field_offset ctx kind name);
        let inner = new_local ctx field in
        local_set ctx inner;
        nested_released ctx inner field;
        local_get ctx inner;
        numeric ctx Numeric_op.I32_wrap_i64;
        i32_const ctx Memory_layout.object_record_bytes;
        frees_call ctx Frees_runtime.release_record_routine
      end)
    (Record_layout.order ctx.shared.facts.records (object_fields kind))

let scalar_site ctx binding =
  match ctx.shared.frees with
  | Some frees ->
      let site = Scalar_sites.site_of_binding frees.scalars binding in
      copy_answered ctx "Scalar_sites.site_of_binding" (site <> None);
      site
  | None -> None

let scalar_receiver ctx (receiver : expression) =
  match receiver with
  | Name (_, Local { binding; _ }, _) -> Option.map (fun n -> (n, binding)) (scalar_site ctx binding)
  | _ -> None

let is_scalar_receiver ctx receiver : bool = scalar_receiver ctx receiver <> None

let site_field ctx n kind key =
  let field = field_kind kind key in
  match Hashtbl.find_opt ctx.fields (n, key) with
  | Some l -> (l, field)
  | None -> let l = new_local ctx field in Hashtbl.replace ctx.fields (n, key) l; (l, field)

let scalar_field ctx receiver key =
  match scalar_receiver ctx receiver with
  | Some (n, binding) -> site_field ctx n (binding_kind_known ctx binding) key
  | None -> invalid_arg "Lower: a field of no replaced object"

type slots = (int * Value_kind.t) list

let is_value ctx (kind : Value_kind.t) : bool = Value_records.is_value_kind ctx.shared.values (Some kind)

let fresh_slots ctx kind : slots =
  Long_lists.map (fun k -> (new_local ctx k, k)) (Inline_layout.kinds ctx.shared.facts.records (object_fields kind))

let flat_slots ctx binding : slots =
  match B.find_opt ctx.flat binding with
  | Some s -> s
  | None ->
      let s = fresh_slots ctx (binding_kind_known ctx binding) in
      B.replace ctx.flat binding s;
      s

let slots_copied ctx (src : slots) (dst : slots) =
  if src != dst then begin
    let in_dst = Hashtbl.create 16 in
    List.iter (fun (x, _) -> Hashtbl.replace in_dst x ()) dst;
    let crosses = List.exists2 (fun (s, _) (d, _) -> s <> d && Hashtbl.mem in_dst s) src dst in
    let src =
      if not crosses then src
      else Long_lists.map (fun (s, k) -> let t = new_local ctx k in local_get ctx s; local_set ctx t; (t, k)) src
    in
    List.iter2 (fun (s, _) (d, _) -> if s <> d then (local_get ctx s; local_set ctx d)) src dst
  end

let field_slots ctx kind key (slots : slots) : slots =
  let start, n = Inline_layout.field_range ctx.shared.facts.records (object_fields kind) key in
  List.filteri (fun i _ -> i >= start && i < start + n) slots

let rec unboxed ctx kind : slots =
  let o = new_local ctx kind in
  local_set ctx o;
  List.concat_map
    (fun name ->
      let field = field_kind kind name in
      entries_address ctx o;
      field_loaded ctx field ~offset:(field_offset ctx kind name);
      if is_value ctx field then unboxed ctx field
      else
        let l = new_local ctx field in
        local_set ctx l;
        [ (l, field) ])
    (Record_layout.order ctx.shared.facts.records (object_fields kind))

let object_built ctx kind (values : (string * Value_kind.t * int) list) =
  let order = Record_layout.order ctx.shared.facts.records (object_fields kind) in
  let count = List.length order in
  i32_const ctx (Objects_runtime.asked_for_entries count);
  runtime_call ctx (Runtime.objects_offset + Runtime.new_object_routine);
  let o = new_local ctx kind in
  local_set ctx o;
  local_get ctx o;
  numeric ctx Numeric_op.I32_wrap_i64;
  add ctx (Wasm_instr.I64_const (Int64.of_int count));
  add ctx (Wasm_instr.Store (Memory_access.store Memory_access.I64_store ~align:3 ~offset:0));
  List.iteri
    (fun i name ->
      entries_address ctx o;
      add ctx (Wasm_instr.I64_const (string_constant_bits ctx.shared name));
      add ctx (Wasm_instr.Store (Memory_access.store Memory_access.I64_store ~align:3 ~offset:(i * Memory_layout.entry_bytes))))
    order;
  List.iter
    (fun (key, field, l) ->
      entries_address ctx o;
      local_get ctx l;
      field_stored ctx field ~offset:(field_offset ctx kind key))
    values;
  local_get ctx o

let rec slots_boxed ctx kind (slots : slots) =
  let values =
    Long_lists.map
      (fun name ->
        let field = field_kind kind name in
        let mine = field_slots ctx kind name slots in
        if is_value ctx field then begin
          slots_boxed ctx field mine;
          let l = new_local ctx field in
          local_set ctx l;
          (name, field, l)
        end
        else (name, field, fst (List.hd mine)))
      (Record_layout.order ctx.shared.facts.records (object_fields kind))
  in
  object_built ctx kind values

let inline_items ctx (kind : Value_kind.t) =
  if not (Value_records.is_inline_array ctx.shared.values (Some kind)) then None
  else
    match kind with
    | Array (Kava_types.Record fields) -> Some (Value_kind.Object fields, Inline_layout.item_shift ctx.shared.facts.records fields)
    | _ -> None

let is_inline ctx kind : bool = inline_items ctx kind <> None

let slot_access (kind : Value_kind.t) =
  match kind with
  | Number -> (Memory_access.F64_load, Memory_access.F64_store, 3)
  | Integer -> (Memory_access.I64_load, Memory_access.I64_store, 3)
  | Boolean -> (Memory_access.I32_load, Memory_access.I32_store, 2)
  | Text | Array _ | Object _ | Map _ | Set _ -> invalid_arg "Lower: a slot of no scalar kind"

let item_range_loaded ctx ~at ~first (kinds : Value_kind.t list) : slots =
  Long_lists.mapi
    (fun k slot_kind ->
      let load, _, align = slot_access slot_kind in
      local_get ctx at;
      record_load ctx load ~align ~offset:(8 * (first + k));
      let l = new_local ctx slot_kind in
      local_set ctx l;
      (l, slot_kind))
    kinds

let item_slots_loaded ctx ~at (item : Value_kind.t) : slots =
  item_range_loaded ctx ~at ~first:0 (Inline_layout.kinds ctx.shared.facts.records (object_fields item))

let rec is_inline_chain ctx (e : expression) : bool =
  match e with
  | Index { receiver; _ } -> (match Node_kinds.natural ctx.shared.facts receiver with Some (Array _ as k) -> is_inline ctx k | _ -> false)
  | Member { receiver; _ } -> is_inline_chain ctx receiver
  | _ -> false

let item_slots_stored ctx ~at (slots : slots) =
  List.iteri
    (fun k (l, slot_kind) ->
      let _, store, align = slot_access slot_kind in
      local_get ctx at;
      local_get ctx l;
      add ctx (Wasm_instr.Store (Memory_access.store store ~align ~offset:(8 * k))))
    slots

let inline_appended ctx ~a ~shift ~at ~length =
  local_get ctx a;
  add ctx (Wasm_instr.I64_const 1L);
  i32_const ctx shift;
  array_call ctx Runtime.reserve_routine;
  local_get ctx a;
  array_length ctx;
  local_set ctx length;
  let index = new_local ctx Value_kind.Integer in
  local_get ctx length;
  local_set ctx index;
  item_address_shifted ctx ~array:a ~index:(Index_i64 index) shift;
  local_set ctx at;
  local_get ctx a;
  numeric ctx Numeric_op.I32_wrap_i64;
  local_get ctx length;
  add ctx (Wasm_instr.I64_const 1L);
  numeric ctx Numeric_op.I64_add;
  add ctx (Wasm_instr.Local_tee (Local_index.of_int length));
  add ctx (Wasm_instr.Store (Memory_access.store Memory_access.I64_store ~align:3 ~offset:Memory_layout.record_length_offset))

let rec owned_plan ?(family = Deep) ctx (kind : Value_kind.t) : int option =
  match kind with
  | Number | Integer | Boolean | Text -> None
  | Object _ | Array _ | Map _ | Set _ -> (
      match Hashtbl.find_opt ctx.shared.plans (kind, family) with
      | Some id -> Some id
      | None ->
          let id = ctx.shared.plan_count in
          ctx.shared.plan_count <- id + 1;
          Hashtbl.replace ctx.shared.plans (kind, family) id;
          let child (k : Value_kind.t) =
            match k, family with
            | Text, _ -> Some Owned_release.text_plan
            | _, Deep -> owned_plan ctx k
            | _, (Shallow | Texts_only) -> None
          in
          let words =
            match kind with
            | Object fields ->
                let owned =
                  List.filter_map
                    (fun name -> Option.map (fun c -> [ field_offset ctx kind name; c ]) (child (field_kind kind name)))
                    (Record_layout.order ctx.shared.facts.records fields)
                in
                Owned_release.record_form :: List.length owned :: Long_lists.concat_map Fun.id owned
            | Array _ ->
                let items =
                  if inline_items ctx kind <> None || item_layout kind <> Item_layout.Values then Owned_release.leaf_plan
                  else if family = Shallow && item_kind kind <> Value_kind.Text then Owned_release.leaf_plan
                  else Option.value ~default:Owned_release.leaf_plan (child (item_kind kind))
                in
                [ Owned_release.array_form; items ]
            | Map (_, value) ->
                let values =
                  match Item_layout.of_item value, Value_kind.of_shape value, family with
                  | Some Item_layout.Values, Some k, Deep when k <> Value_kind.Text -> Option.value ~default:Owned_release.leaf_plan (owned_plan ctx k)
                  | _ -> Owned_release.leaf_plan
                in
                [ Owned_release.collection_form; values; Maps_runtime.map_stride ]
            | Set _ -> [ Owned_release.collection_form; Owned_release.leaf_plan; Maps_runtime.set_stride ]
            | Number | Integer | Boolean | Text -> invalid_arg "Lower: a plan of no block"
          in
          Hashtbl.replace ctx.shared.plan_words id words;
          Some id)

let plan_released ctx plan =
  numeric ctx Numeric_op.I32_wrap_i64;
  i32_const ctx plan;
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + Runtime.allocate_routine) ();
  add ctx (Wasm_instr.Call (Func_index.of_int (release_first ctx.shared)))

let released_plan ctx binding : int option =
  match ctx.shared.frees with
  | Some frees when Owned_frees.is_owner frees.owned binding
                    && not (Value_records.is_flat_binding ctx.shared.values binding)
                    && not (B.mem ctx.shared.facts.top_level binding && Escapes.is_named_by_a_function frees.escapes binding) ->
      owned_plan ctx (binding_kind_known ctx binding)
  | _ -> None

let owner_released ctx binding =
  match released_plan ctx binding with
  | None -> ()
  | Some plan ->
      let place = place_of_binding ctx binding in
      place_read ctx place;
      plan_released ctx plan;
      add ctx (Wasm_instr.I64_const 0L);
      place_written ctx place

let counts ctx = match ctx.shared.frees with Some f -> f.counts | None -> String_counts.none

let text_shared ctx = frees_call ctx Frees_runtime.text_shared_routine

let text_dropped ctx =
  numeric ctx Numeric_op.I32_wrap_i64;
  frees_call ctx Frees_runtime.text_dropped_routine

let local_dropped ctx l =
  local_get ctx l;
  text_dropped ctx;
  add ctx (Wasm_instr.I64_const 0L);
  local_set ctx l

let temporaries_dropped ctx =
  List.iter (local_dropped ctx) (List.rev ctx.temporaries);
  ctx.temporaries <- []

let scoped_released ctx = function Owner binding -> owner_released ctx binding | Counted_text l -> local_dropped ctx l

let scopes_released ctx ~depth =
  let open_scopes = List.length ctx.owner_scopes in
  List.iteri (fun i scoped -> if open_scopes - i > depth then List.iter (scoped_released ctx) scoped) ctx.owner_scopes

let scope_entered ctx = ctx.owner_scopes <- [] :: ctx.owner_scopes

let scope_left ctx =
  match ctx.owner_scopes with
  | scoped :: outer -> List.iter (scoped_released ctx) scoped; ctx.owner_scopes <- outer
  | [] -> invalid_arg "Lower: a scope left that was never entered"

let scoped_declared ctx s =
  match ctx.owner_scopes with
  | scoped :: outer -> ctx.owner_scopes <- (s :: scoped) :: outer
  | [] -> invalid_arg "Lower: a scope's value declared outside every scope"

let owner_declared ctx binding = if released_plan ctx binding <> None then scoped_declared ctx (Owner binding)

let text_held ctx l = scoped_declared ctx (Counted_text l)

let counted ctx (e : expression) =
  let kept () =
    let t = new_typed_local ctx Value_type.I64 in
    add ctx (Wasm_instr.Local_tee (Local_index.of_int t));
    t
  in
  match String_counts.action (counts ctx) e with
  | Nothing -> ()
  | Share -> text_shared ctx
  | Drop_after -> ctx.temporaries <- kept () :: ctx.temporaries
  | Share_drop_after -> text_shared ctx; ctx.temporaries <- kept () :: ctx.temporaries
  | Held -> text_held ctx (kept ())
  | Share_held -> text_shared ctx; text_held ctx (kept ())

let texts_copied ctx (kind : Value_kind.t) =
  if kind = Value_kind.Array Kava_types.Text && String_counts.counting (counts ctx) then begin
    let t = new_typed_local ctx Value_type.I64 in
    add ctx (Wasm_instr.Local_tee (Local_index.of_int t));
    frees_call ctx Frees_runtime.texts_shared_routine;
    local_get ctx t
  end

let is_counted_place ctx binding (place : place) : bool =
  String_counts.counting (counts ctx)
  && place_kind place = Value_kind.Text
  && (match place with Global_place _ -> true | Local_place _ -> String_counts.is_holding (counts ctx) binding)

let counted_written ctx place =
  let fresh = new_typed_local ctx Value_type.I64 and old = new_typed_local ctx Value_type.I64 in
  local_set ctx fresh;
  place_read ctx place;
  local_set ctx old;
  local_get ctx fresh;
  place_written ctx place;
  local_get ctx old;
  text_dropped ctx

let write_site_holds ctx (w : write) =
  match ctx.shared.frees with
  | Some f -> (
      match Escapes.write_site_index f.escapes w with
      | Some n -> Hashtbl.mem ctx.slots n || Pass_reset.is_in_proved_loop f.passes n
      | None -> false)
  | None -> false

let slot_released ctx slot n (form : Escapes.form) =
  (match form, Hashtbl.find_opt ctx.shared.boxed_kinds n with
   | Boxed, Some kind ->
       local_get ctx slot;
       add ctx (Wasm_instr.I64_const 0L);
       numeric ctx Numeric_op.I64_ne;
       let label = Code.if_ ctx.code Block_type.Empty in
       nested_released ctx slot kind;
       Code.end_ ctx.code label
   | Boxed, None -> invalid_arg "Lower: a Boxed site with no kind"
   | _ -> ());
  let texts_plan =
    match form, String_counts.site_kind (counts ctx) n with
    | (Array_literal | Split | Array_sliced | Object_literal), Some kind -> owned_plan ~family:Texts_only ctx kind
    | _ -> None
  in
  local_get ctx slot;
  match texts_plan with
  | Some plan -> plan_released ctx plan
  | None ->
  numeric ctx Numeric_op.I32_wrap_i64;
  match form with
  | Text_joined | Text_appended | Templated | Sliced | Joined | Stringified | Remade -> frees_call ctx Frees_runtime.text_dropped_routine
  | Array_literal | Split | Array_sliced -> i32_const ctx Memory_layout.inline_room; frees_call ctx Frees_runtime.release_record_routine
  | Object_literal | Boxed -> i32_const ctx Memory_layout.object_record_bytes; frees_call ctx Frees_runtime.release_record_routine
  | Collection -> maps_call ctx Maps_runtime.release_routine
  | Grown -> invalid_arg "Lower: a push's growth released"
  | Collection_grown -> invalid_arg "Lower: a Map's or Set's growth released (a site of the frames' walk alone)"

let slots_released ctx = List.iter (fun (slot, n, form) -> slot_released ctx slot n form) ctx.released

let walk_event ctx event =
  let lowering : Walk_holds.lowering =
    {
      code = ctx.code;
      flag_local = (fun () -> new_typed_local ctx Value_type.I32);
      owner_value =
        (fun binding ->
          let place = place_of_binding ctx binding in
          let l = new_local ctx (place_kind place) in
          place_read ctx place;
          local_set ctx l;
          l);
      release = (fun binding -> Option.map (fun plan () -> plan_released ctx plan) (released_plan ctx binding));
    }
  in
  Walk_holds.event ctx.walk_holds lowering event

let loop_depth ctx (l : loop_labels) =
  let rec from_inner = function [] -> invalid_arg "Lower: a loop not open" | x :: rest -> if x == l then List.length rest + 1 else from_inner rest in
  from_inner ctx.loops

let jumped ctx (l : loop_labels) =
  scopes_released ctx ~depth:l.scope_depth;
  walk_event ctx (Walk_holds.Jumped { depth = loop_depth ctx l })

let copy_scopes_released ctx (exit : Code.Label.t option) = if exit <> None then scopes_released ctx ~depth:(ctx.copy_depth - 1)

let owners_released_at_return ctx =
  scopes_released ctx ~depth:0;
  walk_event ctx (Walk_holds.Jumped { depth = 0 })

let is_held_root ctx (receiver : expression) : bool =
  match ctx.shared.frees with Some frees -> Owned_frees.is_held_place frees.owned receiver | None -> false

let part_dropped ctx (kind : Value_kind.t) =
  match owned_plan ctx kind with
  | Some plan -> plan_released ctx plan
  | None -> add ctx Wasm_instr.Drop

let copy_statement : (context -> statement -> unit) ref = ref (fun _ _ -> invalid_arg "Lower: copy_statement read before it is set")

let rec value ctx (e : expression) : Value_kind.t option =
  let kind = lowered ctx e in
  site_kept ctx e;
  counted ctx e;
  kind

and lowered ctx (e : expression) : Value_kind.t option =
  match Map_forms.form ~kind_of:(Node_kinds.natural ctx.shared.facts) e with
  | Some (Method c) ->
      let dropped =
        match c.collection with
        | Map (_, value) when is_held_root ctx c.receiver -> (
            match Value_kind.of_shape value with
            | Some vk when owned_plan ctx vk <> None && Item_layout.of_item value = Some Item_layout.Values ->
                Some
                  (fun ~found ->
                    local_get ctx found;
                    let label = Code.if_ ctx.code Block_type.Empty in
                    local_get ctx found;
                    add ctx (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:Lower_maps.value_offset));
                    part_dropped ctx vk;
                    Code.end_ ctx.code label)
            | _ -> None)
        | _ -> None
      in
      Some (Lower_maps.called { (maps_writer ctx) with dropped } c)
  | Some (Size receiver) ->
      known ctx ~kind:(Option.get (Node_kinds.natural ctx.shared.facts receiver)) receiver;
      Lower_maps.size (maps_writer ctx);
      Some Value_kind.Integer
  | Some (Iterator _ | Unwritten_method _) -> invalid_arg "Lower: a Map's form Lower_refusals refuses"
  | None -> plain_lowered ctx e

and plain_lowered ctx (e : expression) : Value_kind.t option =
  let facts = ctx.shared.facts in
  match e with
  | _ when Value_records.is_boxed ctx.shared.values e ->
      let kind = Option.get (Value_records.record_kind ctx.shared.values e) in
      slots_boxed ctx kind (flat_lowered ctx ~kind e);
      Some kind
  | Number _ -> (
      match Node_kinds.literal facts e with
      | { kind = Integer; value } -> add ctx (Wasm_instr.I64_const (Int64.of_float value)); Some Value_kind.Integer
      | { value; _ } -> add ctx (Wasm_instr.F64_const value); Some Value_kind.Number)
  | Text s -> string_constant ctx s; Some Value_kind.Text
  | Template (parts, expressions, _) -> templated ctx parts expressions; Some Value_kind.Text
  | Boolean b -> i32_const ctx (if b then 1 else 0); Some Value_kind.Boolean
  | Name ("NaN", Global _, _) -> add ctx (Wasm_instr.F64_const Float.nan); Some Value_kind.Number
  | Name ("Infinity", Global _, _) -> add ctx (Wasm_instr.F64_const Float.infinity); Some Value_kind.Number
  | Name (_, Local { binding; _ }, _) when Option.is_some (read_constant ctx binding) -> (
      let c = Option.get (read_constant ctx binding) in
      match Constant_bindings.number c with
      | Some (Integer, value) -> add ctx (Wasm_instr.I64_const (Int64.of_float value)); Some Value_kind.Integer
      | Some (_, value) -> add ctx (Wasm_instr.F64_const value); Some Value_kind.Number
      | None -> known ctx ~kind:c.kind c.literal; Some c.kind)
  | Name (_, slot, position) ->
      let binding = slot_binding slot in
      let place = place_of_binding ctx binding in
      place_read ctx place;
      (match ctx.shared.frees with
       | Some frees when Owned_frees.is_moved frees.owned binding position.offset && released_plan ctx binding <> None ->
           add ctx (Wasm_instr.I64_const 0L);
           place_written ctx place
       | _ -> ());
      Some (place_kind place)
  | Member { receiver; key; _ } when is_inline_chain ctx receiver ->
      let at, first, outer = inline_field ctx receiver in
      let start, _ = Inline_layout.field_range ctx.shared.facts.records (object_fields outer) key in
      let field = field_kind outer key in
      let load, _, align = slot_access field in
      local_get ctx at;
      record_load ctx load ~align ~offset:(8 * (first + start));
      Some field
  | Member { receiver; key; _ } when Value_records.is_flat_form ctx.shared.values receiver ->
      let kind = Option.get (Value_records.record_kind ctx.shared.values receiver) in
      let field = field_kind kind key in
      (match field_slots ctx kind key (slots ctx ~kind receiver) with
       | [ (l, _) ] -> local_get ctx l
       | _ -> invalid_arg "Lower: a value record's field read as one value");
      Some field
  | Member { receiver; key; _ } when is_scalar_receiver ctx receiver ->
      let l, field = scalar_field ctx receiver key in
      local_get ctx l;
      Some field
  | Unary { operator = Not; operand; _ } ->
      let kind = number_or (value ctx operand) in
      truth ctx kind;
      numeric ctx Numeric_op.I32_eqz;
      Some Value_kind.Boolean
  | Unary { operator = Negate; operand; position; _ } -> (
      let kind = number_or (Node_kinds.natural facts e) in
      match kind with
      | Integer -> (
          let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Negated, _) -> true | _ -> false in
          match trap_found ctx position ~is_wanted with
          | Some trap when Trap_census.is_written ctx.shared.census trap None ->
              known ctx ~kind operand;
              Lower_traps.negated_checked (emitter ctx) ctx.shared.census trap;
              Some Value_kind.Integer
          | Some trap ->
              Trap_census.recorded ctx.shared.census trap Trap_census.Elided;
              add ctx (Wasm_instr.I64_const 0L); known ctx ~kind operand; numeric ctx Numeric_op.I64_sub; Some Value_kind.Integer
          | None -> add ctx (Wasm_instr.I64_const 0L); known ctx ~kind operand; numeric ctx Numeric_op.I64_sub; Some Value_kind.Integer)
      | _ -> known ctx ~kind:Value_kind.Number operand; numeric ctx Numeric_op.F64_neg; Some Value_kind.Number)
  | Unary { operator = Plus; operand; _ } -> value ctx operand
  | Member { receiver = Name ("Math", Global _, _); key = ("PI" | "E") as key; _ } ->
      add ctx (Wasm_instr.F64_const (if key = "PI" then 0x1.921fb54442d18p+1 else 0x1.5bf0a8b145769p+1));
      Some Value_kind.Number
  | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; _ } ->
      ctx.shared.arguments_called <- true;
      arguments_call ctx Arguments_runtime.array_routine;
      Some (Value_kind.Array Kava_types.Text)
  | New _ when Map_forms.is_made e -> invalid_arg "Lower: a Map or a Set made with no typed place (known makes one)"
  | Call _ when Option.is_some (Global_conversions.called e) -> (
      match Global_conversions.called e with
      | Some (Number_of s) ->
          known ctx ~kind:Value_kind.Text s;
          ctx.shared.number_text_at <- Some (string_constant_address ctx.shared Arguments_runtime.number_text);
          Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + own_routine Runtime.trap_routine) ();
          arguments_call ctx Arguments_runtime.number_routine;
          Some Value_kind.Number
      | Some (String_of n) ->
          templated ctx [ ""; "" ] [ n ];
          Some Value_kind.Text
      | None -> invalid_arg "Lower: a conversion recognised, then not")
  | Unary { operator = Bit_not; operand; _ } ->
      known ctx ~kind:Value_kind.Integer operand;
      numeric ctx Numeric_op.I32_wrap_i64;
      i32_const ctx (-1);
      numeric ctx Numeric_op.I32_xor;
      numeric ctx Numeric_op.I64_extend_i32_s;
      Some Value_kind.Integer
  | Binary { operator; left; right; _ } when Node_kinds.is_bitwise operator ->
      known ctx ~kind:Value_kind.Integer left;
      known ctx ~kind:Value_kind.Integer right;
      bitwise ctx operator;
      Some Value_kind.Integer
  | Binary { operator; left; right; _ } when Node_kinds.is_comparison operator ->
      (match Node_kinds.compared facts ~operator left right with
       | Compared kind ->
           let compared = Node_kinds.tag_compared facts ~operator left right in
           compared_side ctx ~kind ~compared left;
           compared_side ctx ~kind ~compared right;
           (match kind with Text -> text_compared ctx operator | _ -> numeric ctx (comparison kind operator))
       | Never_equal ->
           walked_dropped ctx left;
           walked_dropped ctx right;
           i32_const ctx (if operator = Strict_not_equal then 1 else 0));
      Some Value_kind.Boolean
  | Binary { operator = Add; left; right; _ } when Node_kinds.natural facts e = Some Value_kind.Text ->
      let a = piece ctx left in
      let b = piece ctx right in
      pieces_joined ctx a b ~after:"";
      Some Value_kind.Text
  | Member { receiver; key; _ }
    when (match Node_kinds.natural facts receiver with Some (Value_kind.Object _) -> true | _ -> false) ->
      let kind = Option.get (Node_kinds.natural facts receiver) in
      known ctx ~kind receiver;
      numeric ctx Numeric_op.I32_wrap_i64;
      record_load ctx Memory_access.I32_load ~align:2 ~offset:Memory_layout.record_items_offset;
      let field = field_kind kind key in
      field_loaded ctx field ~offset:(field_offset ctx kind key);
      Some field
  | Object_lit _ when Value_records.is_flat_literal ctx.shared.values e -> invalid_arg "Lower: a flat literal read as one value"
  | Object_lit _ -> invalid_arg "Lower: an object with no typed place (known makes one)"
  | Member { receiver; key = "length"; _ } -> (
      match Node_kinds.natural facts receiver with
      | Some (Array _ as kind) ->
          known ctx ~kind receiver;
          array_length ctx;
          Some Value_kind.Integer
      | _ ->
          known ctx ~kind:Value_kind.Text receiver;
          runtime_call ctx Runtime.length_routine;
          numeric ctx Numeric_op.I64_trunc_sat_f64_s;
          Some Value_kind.Integer)
  | Array_lit (items, _) ->
      let kind = match Node_kinds.natural facts e with Some k -> k | None -> invalid_arg "Lower: an array literal with no kind" in
      array_made ctx kind items;
      Some kind
  | Index { receiver; key; position; _ } when Node_kinds.natural facts receiver = Some Value_kind.Text ->
      text_query ctx Builtin_table.Char_at ~receiver ~arguments:[ Single key ] ~position
  | Call { callee = Member { receiver; key; _ }; arguments; position; _ }
    when Node_kinds.natural facts receiver = Some Value_kind.Text
         && (match Builtin_table.text_method_named key with Some (Char_at | At | Code_point_at | Last_index_of | Starts_with | Ends_with) -> true | _ -> false) ->
      text_query ctx (Option.get (Builtin_table.text_method_named key)) ~receiver ~arguments ~position
  | Index { receiver; _ } when (match Node_kinds.natural facts receiver with Some (Array _ as k) -> is_inline ctx k | _ -> false) ->
      invalid_arg "Lower: an inline array's item read as one value"
  | Index { receiver; key; _ } when is_proved_read ctx e ->
      let kind = array_kind facts receiver in
      let layout = item_layout kind in
      known ctx ~kind:Value_kind.Integer key;
      let i = new_local ctx Value_kind.Integer in
      local_set ctx i;
      item_address ~items:(Loop_spans.Access_table.find ctx.proved_items (Read e)) ctx ~array:i ~index:(Index_i64 i) layout;
      item_loaded ctx layout ~offset:0;
      Some (item_kind kind)
  | Index { receiver; key; position; _ } ->
      let kind = array_kind facts receiver in
      let layout = item_layout kind in
      known ctx ~kind receiver;
      let a = new_local ctx kind in
      local_set ctx a;
      known ctx ~kind:Value_kind.Integer key;
      let i = new_local ctx Value_kind.Integer in
      local_set ctx i;
      item_trap_checked ctx position Trap.Indexed ~array:a ~index:i;
      item_address ctx ~array:a ~index:(Index_i64 i) layout;
      item_loaded ctx layout ~offset:0;
      Some (item_kind kind)
  | Call { callee = Member { receiver = New (Name ("Array", Global _, name_at), [ Single length ], _); key = "fill"; _ }; arguments = [ Single filler ]; _ } ->
      let kind = match Node_kinds.natural facts e with Some k -> k | None -> invalid_arg "Lower: a filled array with no kind" in
      array_filled ctx kind ~name_at ~length ~filler;
      Some kind
  | Call { callee = Member { receiver; key = "join"; _ }; arguments = [ Single separator ]; _ } ->
      known ctx ~kind:(array_kind facts receiver) receiver;
      known ctx ~kind:Value_kind.Text separator;
      array_call ctx Runtime.join_routine;
      Some Value_kind.Text
  | Call { callee = Member { receiver; key = "push"; _ }; arguments = [ Single pushed ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _ as k) -> is_inline ctx k | _ -> false) ->
      let kind = array_kind facts receiver in
      let item, shift = Option.get (inline_items ctx kind) in
      known ctx ~kind receiver;
      let a = new_local ctx kind in
      local_set ctx a;
      let s = slots ctx ~kind:item pushed in
      let at = new_typed_local ctx Value_type.I32 and length = new_local ctx Value_kind.Integer in
      inline_appended ctx ~a ~shift ~at ~length;
      item_slots_stored ctx ~at s;
      local_get ctx length;
      Some Value_kind.Integer
  | Call { callee = Member { receiver; key = "push"; _ }; arguments = [ Single pushed ]; _ } ->
      let kind = array_kind facts receiver in
      let layout = item_layout kind in
      known ctx ~kind receiver;
      item_value ctx kind pushed;
      array_call ctx (Item_layout.push_routine layout);
      numeric ctx Numeric_op.I64_trunc_sat_f64_s;
      Some Value_kind.Integer
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments = [ Single start; Single stop ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _) -> true | _ -> false) ->
      let kind = array_kind facts receiver in
      let shift, code =
        match inline_items ctx kind with
        | Some (_, shift) -> (shift, Arrays_runtime.words_code)
        | None -> let layout = item_layout kind in (Item_layout.shift layout, Item_layout.code layout)
      in
      known ctx ~kind receiver;
      known ctx ~kind:Value_kind.Number start;
      known ctx ~kind:Value_kind.Number stop;
      i32_const ctx shift;
      i32_const ctx code;
      array_method_call ctx Array_methods.slice_routine;
      texts_copied ctx kind;
      Some kind
  | Call { callee = Member { receiver; key = "unshift"; _ }; arguments = [ Single pushed ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _) -> true | _ -> false) ->
      let kind = array_kind facts receiver in
      let layout = item_layout kind in
      known ctx ~kind receiver;
      let a = new_local ctx kind in
      local_set ctx a;
      local_get ctx a;
      item_value ctx kind pushed;
      array_call ctx (Item_layout.push_routine layout);
      let length = new_local ctx Value_kind.Number in
      local_set ctx length;
      local_get ctx a;
      i32_const ctx (Item_layout.shift layout);
      array_method_call ctx Array_methods.rotated_routine;
      local_get ctx length;
      numeric ctx Numeric_op.I64_trunc_sat_f64_s;
      Some Value_kind.Integer
  | Call { callee = Member { receiver; key = "last_index_of"; _ }; arguments = [ Single sought ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _) -> true | _ -> false) ->
      known ctx ~kind:(array_kind facts receiver) receiver;
      known ctx ~kind:Value_kind.Boolean sought;
      array_method_call ctx Array_methods.byte_last_index_routine;
      Some Value_kind.Integer
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments; _ } ->
      known ctx ~kind:Value_kind.Text receiver;
      (match arguments with
       | [ Single start; Single stop ] -> known ctx ~kind:Value_kind.Number start; known ctx ~kind:Value_kind.Number stop
       | _ -> invalid_arg "Lower: a slice Lower_refusals refuses");
      runtime_call ctx Runtime.slice_routine;
      Some Value_kind.Text
  | Call { callee = Member { receiver; key; _ }; arguments; position; _ }
    when Option.is_some (String_methods.routine_of_key key) && Node_kinds.natural facts receiver = Some Value_kind.Text ->
      known ctx ~kind:Value_kind.Text receiver;
      let text_handed text =
        i32_const ctx (constant_address ctx.shared text);
        i32_const ctx (String.length text)
      in
      let kinds = Option.value ~default:[] (String_methods.arguments_of_key key) in
      if List.length kinds <> List.length arguments then invalid_arg "Lower: a string method Lower_refusals refuses";
      List.iter2
        (fun argument (kind : String_methods.argument) ->
          match argument with
          | Single a -> known ctx ~kind:(match kind with Text_argument -> Value_kind.Text | Number_argument -> Value_kind.Number) a
          | Spread _ -> invalid_arg "Lower: a spread argument Lower_refusals refuses")
        arguments kinds;
      if key = "to_upper_case" || key = "to_lower_case" then i32_const ctx (if key = "to_upper_case" then 1 else 0);
      Option.iter text_handed (String_methods.stop_text key ~line:position.line);
      if String_methods.is_bounded key then text_handed (String_methods.too_long_text ~line:position.line);
      method_call ctx (Option.get (String_methods.routine_of_key key));
      Some (if key = "split" then Value_kind.Array Kava_types.Text else Value_kind.Text)
  | Call { callee = Member { receiver; key = "char_code_at"; _ }; arguments = [ Single index ]; position; _ } ->
      known ctx ~kind:Value_kind.Text receiver;
      known ctx ~kind:Value_kind.Number index;
      read_call ctx String_reads.char_code_at_routine;
      let trap =
        match trap_found ctx position ~is_wanted:(fun op -> op = Trap.Item_trap Trap.Text_read) with
        | Some trap -> trap
        | None -> failwith "kava bug: a string's char_code_at with no trap proved"
      in
      let u = new_local ctx Value_kind.Number in
      local_set ctx u;
      Lower_traps.unit_checked (emitter ctx) ctx.shared.census trap ~unit:u;
      numeric ctx Numeric_op.I64_trunc_f64_s;
      Some Value_kind.Integer
  | Call { callee = Member { receiver; key = ("index_of" | "includes") as key; _ }; arguments = [ Single sought ]; _ } ->
      known ctx ~kind:Value_kind.Text receiver;
      known ctx ~kind:Value_kind.Text sought;
      add ctx (Wasm_instr.F64_const 0.0);
      read_call ctx String_reads.index_of_routine;
      if key = "includes" then (add ctx (Wasm_instr.I64_const 0L); numeric ctx Numeric_op.I64_ge_s; Some Value_kind.Boolean)
      else Some Value_kind.Integer
  | Call { callee = Name ("index_of_from", (Global _ | Undeclared), _); arguments = [ Single s; Single sought; Single from ]; _ } ->
      known ctx ~kind:Value_kind.Text s;
      known ctx ~kind:Value_kind.Text sought;
      known ctx ~kind:Value_kind.Number from;
      read_call ctx String_reads.index_of_routine;
      Some Value_kind.Integer
  | Binary { operator = Remainder; right; position; _ } when Wrapped_remainders.kept ctx.shared.wrapped e <> None ->
      let step, n = Option.get (Wrapped_remainders.kept ctx.shared.wrapped e) in
      let c =
        match List.find_opt (fun (c : counter) -> c.step == step && Binding.compare c.divisor n = 0) ctx.counters with
        | Some c -> c
        | None -> invalid_arg "Lower: a kept remainder outside its loop's lowering"
      in
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Remainder, _) -> true | _ -> false in
      (match trap_found ctx position ~is_wanted with
       | Some trap -> Lower_traps.wrapped_remainder (emitter ctx) ctx.shared.census trap ~divisor:(fun () -> known ctx ~kind:Value_kind.Integer right) ~counter:c.remainder
       | None -> invalid_arg "Lower: a kept remainder with no trap");
      Some Value_kind.Integer
  | Binary { operator; left; right; position; _ } ->
      let kind = number_or (Node_kinds.natural facts e) in
      known ctx ~kind left;
      known ctx ~kind right;
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap ((Overflow | Remainder), _) -> true | _ -> false in
      binary_applied ~divisor:(Some right) ctx kind operator ~position ~is_wanted;
      Some kind
  | Logical (operator, left, right) ->
      known ctx ~kind:Value_kind.Boolean left;
      let branched right_side =
        let label = Code.if_ ctx.code (Block_type.Value Value_type.I32) in
        (match operator with
         | And -> right_side (); Code.else_ ctx.code label; i32_const ctx 0
         | Or -> i32_const ctx 1; Code.else_ ctx.code label; right_side ()
         | Nullish -> invalid_arg "Lower: `??`");
        Code.end_ ctx.code label
      in
      (match If_conversion.planned facts ctx.shared.census ~budget:Converted_spans.budget ~constant_kind:(constant_kind ctx) ~is_proved_read:(is_proved_read ctx) ~kind:Value_kind.Boolean e with
       | Guarded_read -> guarded_read ctx right
       | Combined -> (
           let start = Code.length ctx.code in
           known ctx ~kind:Value_kind.Boolean right;
           let stop = Code.length ctx.code in
           match Converted_spans.span_checked ~at:start (Code.span ctx.code ~start ~stop) with
           | Converted -> numeric ctx (match operator with And -> Numeric_op.I32_and | Or -> Numeric_op.I32_or | Nullish -> invalid_arg "Lower: `??`")
           | Too_costly ->
               let span = Code.span ctx.code ~start ~stop in
               Code.rewind ctx.code start;
               branched (fun () -> Array.iter (add ctx) span))
       | Branch | Integer_of_test _ | Selected -> branched (fun () -> known ctx ~kind:Value_kind.Boolean right));
      Some Value_kind.Boolean
  | Conditional (test, yes, no) ->
      tested ctx test;
      let kind = number_or (Node_kinds.natural facts e) in
      let branched ~yes ~no =
        let label = Code.if_ ctx.code (Block_type.Value (Kind_value_type.of_kind kind)) in
        yes ();
        Code.else_ ctx.code label;
        no ();
        Code.end_ ctx.code label
      in
      let lowered_arm arm () = known ctx ~kind arm in
      (match
         if String_counts.is_owned_conditional (counts ctx) e then If_conversion.Branch
         else If_conversion.planned facts ctx.shared.census ~budget:Converted_spans.budget ~constant_kind:(constant_kind ctx) ~is_proved_read:(is_proved_read ctx) ~kind e
       with
       | Branch | Combined | Guarded_read -> branched ~yes:(lowered_arm yes) ~no:(lowered_arm no)
       | Integer_of_test { negated } -> (
           if negated then numeric ctx Numeric_op.I32_eqz;
           match kind with
           | Integer -> numeric ctx Numeric_op.I64_extend_i32_u
           | Number -> numeric ctx Numeric_op.F64_convert_i32_u
           | Boolean -> ()
           | Text | Array _ | Object _ | Map _ | Set _ -> failwith "kava bug: If_conversion planned a boxed conditional")
       | Selected -> (
           let start = Code.length ctx.code in
           known ctx ~kind yes;
           let middle = Code.length ctx.code in
           known ctx ~kind no;
           let stop = Code.length ctx.code in
           let yes_span = Code.span ctx.code ~start ~stop:middle and no_span = Code.span ctx.code ~start:middle ~stop in
           let verdict = Converted_spans.span_checked ~at:start (Code.span ctx.code ~start ~stop) in
           Code.rewind ctx.code start;
           match verdict with
           | Converted ->
               let t = new_typed_local ctx Value_type.I32 in
               local_set ctx t;
               Array.iter (add ctx) yes_span;
               Array.iter (add ctx) no_span;
               local_get ctx t;
               add ctx Wasm_instr.Select
           | Too_costly -> branched ~yes:(fun () -> Array.iter (add ctx) yes_span) ~no:(fun () -> Array.iter (add ctx) no_span)));
      Some kind
  | Call { callee = Member { receiver = Name ("Math", Global _, _); key; _ }; arguments; position; _ } -> (
      let singles = Long_lists.map (function Single a -> a | Spread _ -> invalid_arg "Lower: a spread") arguments in
      match number_or (Node_kinds.natural facts e) with
      | Value_kind.Integer ->
          let folded op =
            match singles with
            | [] -> invalid_arg "Lower: Math's min or max of nothing"
            | first :: rest ->
                known ctx ~kind:Value_kind.Integer first;
                List.iter
                  (fun a ->
                    let x = new_local ctx Value_kind.Integer and y = new_local ctx Value_kind.Integer in
                    local_set ctx x;
                    known ctx ~kind:Value_kind.Integer a;
                    local_set ctx y;
                    local_get ctx x; local_get ctx y; local_get ctx x; local_get ctx y;
                    numeric ctx op;
                    add ctx Wasm_instr.Select)
                  rest
          in
          (match key, singles with
           | "min", _ -> folded Numeric_op.I64_lt_s
           | "max", _ -> folded Numeric_op.I64_gt_s
           | ("floor" | "ceil" | "round" | "trunc"), [ a ] -> known ctx ~kind:Value_kind.Integer a
           | "abs", [ a ] ->
               known ctx ~kind:Value_kind.Integer a;
               let x = new_local ctx Value_kind.Integer in
               local_set ctx x;
               local_get ctx x;
               add ctx (Wasm_instr.I64_const 0L); local_get ctx x; numeric ctx Numeric_op.I64_sub;
               local_get ctx x; add ctx (Wasm_instr.I64_const 0L); numeric ctx Numeric_op.I64_ge_s;
               add ctx Wasm_instr.Select;
               (match trap_found ctx position ~is_wanted:(function Trap.Integer_trap (Absolute, _) -> true | _ -> false) with
                | Some trap -> Lower_traps.absolute_checked (emitter ctx) ctx.shared.census trap
                | None -> ())
           | "imul", [ a; b ] ->
               known ctx ~kind:Value_kind.Integer a; numeric ctx Numeric_op.I32_wrap_i64;
               known ctx ~kind:Value_kind.Integer b; numeric ctx Numeric_op.I32_wrap_i64;
               numeric ctx Numeric_op.I32_mul;
               numeric ctx Numeric_op.I64_extend_i32_s
           | _ -> invalid_arg "Lower: a Math method of integers Lower_refusals refuses");
          Some Value_kind.Integer
      | Value_kind.Number ->
          List.iter (known ctx ~kind:Value_kind.Number) singles;
          (match key with
           | "floor" -> numeric ctx F64_floor | "ceil" -> numeric ctx F64_ceil | "trunc" -> numeric ctx F64_trunc
           | "round" -> rounded ctx
           | "abs" -> numeric ctx F64_abs | "sqrt" -> numeric ctx F64_sqrt
           | "min" -> numeric ctx F64_min | "max" -> numeric ctx F64_max
           | "fround" -> numeric ctx F32_demote_f64; numeric ctx F64_promote_f32
           | _ -> invalid_arg "Lower: a Math method Lower_refusals refuses");
          Some Value_kind.Number
      | Boolean | Text | Array _ | Object _ | Map _ | Set _ -> failwith "kava bug: a Math method's answer is no number")
  | Call { callee = Name ("to_number", (Global _ | Undeclared), at); arguments = [ Single a ]; _ } ->
      kept_recorded ctx at;
      known ctx ~kind:Value_kind.Number a;
      Some Value_kind.Number
  | Call { callee = Name (("to_i32" | "to_i64"), (Global _ | Undeclared), at); arguments = [ Single a ]; _ } -> (
      let is_converted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Converted, _) -> true | _ -> false in
      match trap_found ctx at ~is_wanted:is_converted with
      | Some trap ->
          known ctx ~kind:Value_kind.Number a;
          Lower_traps.converted_checked (emitter ctx) ctx.shared.census trap;
          Some Value_kind.Integer
      | None ->
          kept_recorded ctx at;
          known ctx ~kind:Value_kind.Integer a;
          Some Value_kind.Integer)
  | Call { callee = Name ("wrap_i32", (Global _ | Undeclared), at); arguments = [ Single a ]; _ } ->
      (match trap_found ctx at ~is_wanted:(function Trap.Integer_trap (Wrapped, _) -> true | _ -> false) with
       | Some trap -> Lower_traps.wrapped ctx.shared.census trap
       | None -> failwith "kava bug: a wrap_i32 with no trap proved");
      (match Node_kinds.natural facts a with
       | Some Value_kind.Integer -> known ctx ~kind:Value_kind.Integer a
       | _ ->
           known ctx ~kind:Value_kind.Number a;
           numeric ctx Numeric_op.F64_trunc;
           let t = new_local ctx Value_kind.Number in
           add ctx (Wasm_instr.Local_tee (Local_index.of_int t));
           local_get ctx t;
           add ctx (Wasm_instr.F64_const 4294967296.0);
           numeric ctx Numeric_op.F64_div;
           numeric ctx Numeric_op.F64_floor;
           add ctx (Wasm_instr.F64_const 4294967296.0);
           numeric ctx Numeric_op.F64_mul;
           numeric ctx Numeric_op.F64_sub;
           numeric ctx Numeric_op.I64_trunc_sat_f64_u);
      numeric ctx Numeric_op.I32_wrap_i64;
      numeric ctx Numeric_op.I64_extend_i32_s;
      Some Value_kind.Integer
  | Call { callee = Name ((("div_trunc" | "div_floor") as name), (Global _ | Undeclared), at); arguments = [ Single a; Single b ]; _ } -> (
      known ctx ~kind:Value_kind.Integer a;
      known ctx ~kind:Value_kind.Integer b;
      let is_wanted (operation : Trap.operation) : bool =
        match operation, name with
        | Trap.Integer_trap (Divided, _), "div_trunc" | Trap.Integer_trap (Floored, _), "div_floor" -> true
        | _ -> false
      in
      match trap_found ctx at ~is_wanted with
      | Some trap -> Lower_traps.divided_recorded (emitter ctx) ctx.shared.census trap ~constant_divisor:(is_carried_constant ctx b); Some Value_kind.Integer
      | None -> failwith "kava bug: a division with no trap proved")
  | Call { callee = Name (_, slot, _); arguments; _ } -> (
      let binding = slot_binding slot in
      if Value_records.is_flat_result ctx.shared.values binding then invalid_arg "Lower: a call answering slots read as one value";
      match Inlining.plan ctx.shared.inlining ~context:ctx.inline_context ~in_start:ctx.is_start ~read_literal:(fun b -> Option.map (fun (c : Constant_bindings.constant) -> c.literal) (read_constant ctx b)) ~call:e binding arguments with
      | Some plan -> inlined_call ctx plan arguments ~into:None
      | None ->
      arguments_pushed ctx binding arguments;
      add ctx (Wasm_instr.Call (Func_index.of_int (function_index ctx.shared binding)));
      Program_facts.result_kind facts binding)
  | _ -> invalid_arg "Lower: an expression Lower_refusals refuses"

and text_query ctx (m : Builtin_table.text_method) ~receiver ~(arguments : element list) ~position : Value_kind.t option =
  let trap () =
    match trap_found ctx position ~is_wanted:(fun op -> op = Trap.Item_trap Trap.Text_read) with
    | Some trap -> trap
    | None -> failwith "kava bug: a string's read with no trap proved"
  in
  known ctx ~kind:Value_kind.Text receiver;
  let t = new_local ctx Value_kind.Text in
  local_set ctx t;
  let number_held a =
    known ctx ~kind:Value_kind.Number a;
    let n = new_local ctx Value_kind.Number in
    local_set ctx n;
    n
  in
  let text_held a =
    known ctx ~kind:Value_kind.Text a;
    let s = new_local ctx Value_kind.Text in
    local_set ctx s;
    s
  in
  let length () = local_get ctx t; runtime_call ctx Runtime.length_routine in
  let unit_at n = local_get ctx t; local_get ctx n; read_call ctx String_reads.char_code_at_routine in
  let checked_unit n =
    unit_at n;
    let u = new_local ctx Value_kind.Number in
    local_set ctx u;
    Lower_traps.unit_checked (emitter ctx) ctx.shared.census (trap ()) ~unit:u
  in
  let f64 x = add ctx (Wasm_instr.F64_const x) in
  let index_held a =
    let n = number_held a in
    if Node_kinds.natural ctx.shared.facts a <> Some Value_kind.Integer then begin
      local_get ctx n; numeric ctx Numeric_op.F64_trunc; f64 0.0; local_get ctx n; local_get ctx n; numeric ctx Numeric_op.F64_eq;
      add ctx Wasm_instr.Select; local_set ctx n
    end;
    n
  in
  let search s from = local_get ctx t; local_get ctx s; from (); read_call ctx String_reads.index_of_routine in
  match m, arguments with
  | (Char_at | At), [ Single index ] ->
      let n = index_held index in
      if m = At then begin
        local_get ctx n; f64 0.0; numeric ctx Numeric_op.F64_lt;
        let label = Code.if_ ctx.code Block_type.Empty in
        local_get ctx n; length (); numeric ctx Numeric_op.F64_add; local_set ctx n;
        Code.end_ ctx.code label
      end;
      checked_unit n;
      add ctx Wasm_instr.Drop;
      local_get ctx t; local_get ctx n; local_get ctx n; f64 1.0; numeric ctx Numeric_op.F64_add;
      runtime_call ctx Runtime.slice_routine;
      Some Value_kind.Text
  | Code_point_at, [ Single index ] ->
      let n = index_held index in
      checked_unit n;
      let u = new_local ctx Value_kind.Number in
      local_set ctx u;
      let r = new_local ctx Value_kind.Number in
      local_get ctx u; local_set ctx r;
      local_get ctx u; f64 55296.0; numeric ctx Numeric_op.F64_ge;
      local_get ctx u; f64 56319.0; numeric ctx Numeric_op.F64_le;
      numeric ctx Numeric_op.I32_and;
      let lead = Code.if_ ctx.code Block_type.Empty in
      let next = new_local ctx Value_kind.Number in
      local_get ctx n; f64 1.0; numeric ctx Numeric_op.F64_add; local_set ctx next;
      unit_at next;
      let v = new_local ctx Value_kind.Number in
      local_set ctx v;
      local_get ctx v; f64 56320.0; numeric ctx Numeric_op.F64_ge;
      local_get ctx v; f64 57343.0; numeric ctx Numeric_op.F64_le;
      numeric ctx Numeric_op.I32_and;
      let trail = Code.if_ ctx.code Block_type.Empty in
      local_get ctx u; f64 55296.0; numeric ctx Numeric_op.F64_sub; f64 1024.0; numeric ctx Numeric_op.F64_mul;
      local_get ctx v; f64 56320.0; numeric ctx Numeric_op.F64_sub; numeric ctx Numeric_op.F64_add;
      f64 65536.0; numeric ctx Numeric_op.F64_add; local_set ctx r;
      Code.end_ ctx.code trail;
      Code.end_ ctx.code lead;
      local_get ctx r;
      numeric ctx Numeric_op.I64_trunc_f64_s;
      Some Value_kind.Integer
  | Starts_with, [ Single sought ] ->
      let s = text_held sought in
      search s (fun () -> f64 0.0);
      add ctx (Wasm_instr.I64_const 0L);
      numeric ctx Numeric_op.I64_eq;
      Some Value_kind.Boolean
  | Ends_with, [ Single sought ] ->
      let s = text_held sought in
      let from = new_local ctx Value_kind.Number in
      length (); local_get ctx s; runtime_call ctx Runtime.length_routine; numeric ctx Numeric_op.F64_sub; local_set ctx from;
      search s (fun () -> local_get ctx from);
      local_get ctx from; numeric ctx Numeric_op.I64_trunc_f64_s;
      numeric ctx Numeric_op.I64_eq;
      local_get ctx from; f64 0.0; numeric ctx Numeric_op.F64_ge;
      numeric ctx Numeric_op.I32_and;
      Some Value_kind.Boolean
  | Last_index_of, [ Single sought ] ->
      let s = text_held sought in
      let found = new_local ctx Value_kind.Integer and p = new_local ctx Value_kind.Integer and size = new_local ctx Value_kind.Number in
      add ctx (Wasm_instr.I64_const (-1L)); local_set ctx found;
      length (); local_set ctx size;
      search s (fun () -> f64 0.0); local_set ctx p;
      let exit_label = Code.block ctx.code Block_type.Empty in
      let top = Code.loop ctx.code Block_type.Empty in
      local_get ctx p; add ctx (Wasm_instr.I64_const 0L); numeric ctx Numeric_op.I64_lt_s; Code.br_if ctx.code exit_label;
      local_get ctx p; local_set ctx found;
      local_get ctx p; numeric ctx Numeric_op.F64_convert_i64_s; local_get ctx size; numeric ctx Numeric_op.F64_ge; Code.br_if ctx.code exit_label;
      search s (fun () -> local_get ctx p; numeric ctx Numeric_op.F64_convert_i64_s; f64 1.0; numeric ctx Numeric_op.F64_add);
      local_set ctx p;
      Code.br ctx.code top;
      Code.end_ ctx.code top;
      Code.end_ ctx.code exit_label;
      local_get ctx found;
      Some Value_kind.Integer
  | _ -> invalid_arg "Lower: a string's query Lower_refusals refuses"

and arguments_pushed ctx binding arguments =
  let f =
    match B.find_opt ctx.shared.facts.functions binding with
    | Some (_, f) -> f
    | None -> invalid_arg "Lower: a call of no top-level function"
  in
  let kinds = Array.of_list (Program_facts.parameter_kinds f) in
  List.iteri
    (fun i argument ->
      match argument with
      | Single a when i < Array.length kinds && kinds.(i) <> None ->
          let kind = Option.get kinds.(i) in
          if Value_records.is_flat_binding ctx.shared.values (Binding.nth f.definition.base i) then
            List.iter (fun (l, _) -> local_get ctx l) (slots ctx ~kind a)
          else known ctx ~kind a
      | _ -> invalid_arg "Lower: an argument with no parameter kind")
    arguments

and slots ctx ~kind (e : expression) : slots =
  if Value_records.is_flat_form ctx.shared.values e then flat_lowered ctx ~kind e
  else begin
    known ctx ~kind e;
    unboxed ctx kind
  end

and flat_lowered ctx ~kind (e : expression) : slots =
  match e with
  | Object_lit (parts, _) ->
      let parts = Union_facts.literal_parts (object_fields kind) parts in
      let values =
        Long_lists.map
          (fun part ->
            match part with
            | Field { key; value = v } ->
                let field = field_kind kind key in
                if is_value ctx field then (key, slots ctx ~kind:field v)
                else begin
                  known ctx ~kind:field v;
                  let l = new_local ctx field in
                  local_set ctx l;
                  (key, [ (l, field) ])
                end
            | Object_spread _ -> invalid_arg "Lower: a spread in an object")
          parts
      in
      let latest = List.rev values in
      List.concat_map (fun name -> List.assoc name latest) (Record_layout.order ctx.shared.facts.records (object_fields kind))
  | Name (_, Local { binding; _ }, _) -> flat_slots ctx binding
  | Call { callee = Name (_, slot, _); arguments; _ } -> (
      let binding = slot_binding slot in
      let into = fresh_slots ctx kind in
      match Inlining.plan ctx.shared.inlining ~context:ctx.inline_context ~in_start:ctx.is_start ~read_literal:(fun b -> Option.map (fun (c : Constant_bindings.constant) -> c.literal) (read_constant ctx b)) ~call:e binding arguments with
      | Some plan -> ignore (inlined_call ctx plan arguments ~into:(Some into)); into
      | None ->
          arguments_pushed ctx binding arguments;
          add ctx (Wasm_instr.Call (Func_index.of_int (function_index ctx.shared binding)));
          List.iter (fun (l, _) -> local_set ctx l) (List.rev into);
          into)
  | Member { receiver; key; _ } when is_inline_chain ctx receiver ->
      let at, first, outer = inline_field ctx receiver in
      let start, n = Inline_layout.field_range ctx.shared.facts.records (object_fields outer) key in
      item_range_loaded ctx ~at ~first:(first + start)
        (List.filteri (fun i _ -> i >= start && i < start + n) (Inline_layout.kinds ctx.shared.facts.records (object_fields outer)))
  | Member { receiver; key; _ } ->
      let outer = Option.get (Value_records.record_kind ctx.shared.values receiver) in
      field_slots ctx outer key (slots ctx ~kind:outer receiver)
  | Index _ ->
      let at, _, item = inline_field ctx e in
      item_slots_loaded ctx ~at item
  | Conditional (test, yes, no) ->
      tested ctx test;
      let into = fresh_slots ctx kind in
      let label = Code.if_ ctx.code Block_type.Empty in
      slots_copied ctx (slots ctx ~kind yes) into;
      Code.else_ ctx.code label;
      slots_copied ctx (slots ctx ~kind no) into;
      Code.end_ ctx.code label;
      into
  | _ -> invalid_arg "Lower: a flat form Value_records doesn't name"

and inline_field ctx (e : expression) : int * int * Value_kind.t =
  match e with
  | Index { receiver; key; position; _ } ->
      let array = array_kind ctx.shared.facts receiver in
      let item, shift = match inline_items ctx array with Some x -> x | None -> invalid_arg "Lower: an item of no inline array" in
      let at = new_typed_local ctx Value_type.I32 in
      (match Loop_spans.Access_table.find_opt ctx.proved_items (Read e) with
       | Some items ->
           known ctx ~kind:Value_kind.Integer key;
           let i = new_local ctx Value_kind.Integer in
           local_set ctx i;
           item_address_shifted ~items ctx ~array:i ~index:(Index_i64 i) shift
       | None ->
           known ctx ~kind:array receiver;
           let a = new_local ctx array in
           local_set ctx a;
           known ctx ~kind:Value_kind.Integer key;
           let i = new_local ctx Value_kind.Integer in
           local_set ctx i;
           item_trap_checked ctx position Trap.Indexed ~array:a ~index:i;
           item_address_shifted ctx ~array:a ~index:(Index_i64 i) shift);
      local_set ctx at;
      (at, 0, item)
  | Member { receiver; key; _ } ->
      let at, first, outer = inline_field ctx receiver in
      let start, _ = Inline_layout.field_range ctx.shared.facts.records (object_fields outer) key in
      (at, first + start, field_kind outer key)
  | _ -> invalid_arg "Lower: no inline item"

and rounded ctx =
  let x = new_local ctx Value_kind.Number in
  add ctx (Wasm_instr.Local_tee (Local_index.of_int x));
  numeric ctx Numeric_op.F64_ceil;
  local_get ctx x;
  numeric ctx Numeric_op.F64_floor;
  local_get ctx x;
  local_get ctx x;
  numeric ctx Numeric_op.F64_floor;
  numeric ctx Numeric_op.F64_sub;
  add ctx (Wasm_instr.F64_const 0.5);
  numeric ctx Numeric_op.F64_ge;
  add ctx Wasm_instr.Select

and walked_dropped ctx e =
  match value ctx e with Some _ -> add ctx Wasm_instr.Drop | None -> ()

and known ctx ~kind e =
  match e, kind with
  | New _, (Map _ | Set _) when Map_forms.is_made e ->
      maps_call ctx Maps_runtime.new_routine;
      let texts =
        match kind with
        | Map (k, v) -> (if k = Kava_types.Text then Maps_runtime.texts_keys else 0) + if v = Kava_types.Text then Maps_runtime.texts_values else 0
        | Set k -> if k = Kava_types.Text then Maps_runtime.texts_keys + Maps_runtime.texts_set else 0
        | _ -> 0
      in
      if texts <> 0 && String_counts.counting (counts ctx) then begin
        ctx.shared.frees_called.(Frees_runtime.text_dropped_routine) <- true;
        let m = new_typed_local ctx Value_type.I64 in
        add ctx (Wasm_instr.Local_tee (Local_index.of_int m));
        numeric ctx Numeric_op.I32_wrap_i64;
        i32_const ctx texts;
        add ctx (Wasm_instr.Store (Memory_access.store Memory_access.I32_store ~align:2 ~offset:Maps_runtime.texts_offset));
        local_get ctx m
      end;
      site_kept ctx e
  | Object_lit (parts, _), Object _ when not (Value_records.is_flat_literal ctx.shared.values e) -> object_made ctx kind parts; site_kept ctx e
  | (Number _ | Unary { operator = Negate; operand = Number _; _ }), Value_kind.Number
    when Node_kinds.natural ctx.shared.facts e = Some Value_kind.Integer ->
      let literal = match e with Unary { operand; _ } -> operand | _ -> e in
      add ctx (Wasm_instr.F64_const (Node_kinds.literal ctx.shared.facts literal).value);
      (match e with Number _ -> () | _ -> numeric ctx Numeric_op.F64_neg)
  | _ ->
  match value ctx e, kind with
  | Some k, _ when Value_kind.equal k kind -> ()
  | Some Value_kind.Integer, Value_kind.Number -> numeric ctx Numeric_op.F64_convert_i64_s
  | found, _ ->
      let word (k : Value_kind.t option) = match k with Some Value_kind.Integer -> "an integer" | Some Value_kind.Number -> "a number" | Some Value_kind.Text -> "a string" | Some Value_kind.Boolean -> "a boolean" | Some _ -> "a container" | None -> "no kind" in
      let place = match Ast_places.expression_place e with Some p -> Printf.sprintf " (%s at line %d, column %d)" (Expression_text.expression_form e) p.line p.column | None -> " (" ^ Expression_text.expression_form e ^ ")" in
      failwith (Printf.sprintf "kava bug: an operand's kind is not its operation's: %s where %s is wanted%s" (word found) (word (Some kind)) place)

and maps_writer ctx : Lower_maps.writer =
  {
    code = ctx.code;
    known = (fun kind e -> known ctx ~kind e);
    local = new_typed_local ctx;
    call = maps_call ctx;
    dropped = None;
    counted = String_counts.counting (counts ctx);
    text_shared = (fun () -> text_shared ctx);
    text_dropped = (fun () -> text_dropped ctx);
    missing =
      (fun position ~found ->
        match trap_found ctx position ~is_wanted:(fun op -> op = Trap.Item_trap Trap.Missing) with
        | Some trap -> Lower_traps.missing_checked (emitter ctx) ctx.shared.census trap ~found
        | None -> failwith "kava bug: a Map's get with no trap proved");
  }

and guarded_read ctx right =
  match right with
  | Index { receiver; key; position; _ } -> (
      let g = new_typed_local ctx Value_type.I32 in
      add ctx (Wasm_instr.Local_tee (Local_index.of_int g));
      let start = Code.length ctx.code in
      let kind = array_kind ctx.shared.facts receiver in
      let layout = item_layout kind in
      known ctx ~kind receiver;
      let a = new_local ctx kind in
      local_set ctx a;
      known ctx ~kind:Value_kind.Integer key;
      let i = new_local ctx Value_kind.Integer in
      local_set ctx i;
      let trap =
        match trap_found ctx position ~is_wanted:(fun op -> op = Trap.Item_trap Trap.Indexed) with
        | Some trap -> trap
        | None -> failwith "kava bug: an item's read with no trap proved"
      in
      let guarded =
        Lower_traps.item_read_guarded (emitter ctx) ctx.shared.census trap ~guard:g ~array:a ~index:i
          ~address:(fun () -> item_address ctx ~array:a ~index:(Index_i64 i) layout)
          ~load:(Item_layout.load layout ~offset:0)
      in
      let stop = Code.length ctx.code in
      match Converted_spans.span_checked ~guarded ~at:start (Code.span ctx.code ~start ~stop) with
      | Converted -> numeric ctx Numeric_op.I32_and
      | Too_costly -> failwith "kava bug: If_conversion: a guarded read past its budget (its shape bounds it)")
  | _ -> failwith "kava bug: If_conversion planned a guarded read of no item"

and array_made ctx kind items =
  match inline_items ctx kind with
  | Some (item, shift) -> inline_made ctx kind item shift items
  | None ->
  if List.exists (function Spread _ -> true | Single _ -> false) items then spread_made ctx kind items
  else
  let layout = item_layout kind in
  let shift = Item_layout.shift layout in
  i32_const ctx (List.length items);
  i32_const ctx shift;
  i32_const ctx (Item_layout.code layout);
  array_call ctx Runtime.new_array_routine;
  let a = new_local ctx kind in
  local_set ctx a;
  List.iteri
    (fun i item ->
      match item with
      | Single v ->
          item_address ctx ~array:a ~index:First_item layout;
          item_value ctx kind v;
          add ctx (Wasm_instr.Store (Item_layout.store layout ~offset:(i lsl shift)))
      | Spread _ -> invalid_arg "Lower: a spread in an array")
    items;
  local_get ctx a

and array_filled ctx kind ~name_at ~length ~filler =
  let layout = item_layout kind in
  let shift = Item_layout.shift layout in
  known ctx ~kind:Value_kind.Integer length;
  let n = new_local ctx Value_kind.Integer in
  local_set ctx n;
  (match trap_found ctx name_at ~is_wanted:(fun op -> op = Trap.Made_length) with
   | Some trap -> Lower_traps.length_checked (emitter ctx) ctx.shared.census trap ~length:n
   | None -> failwith "kava bug: an array's length with no trap proved");
  item_value ctx kind filler;
  let stored_type = match layout with Item_layout.Doubles | Integer_doubles -> Value_type.F64 | Words | Values -> Value_type.I64 | Bytes -> Value_type.I32 in
  let v = new_typed_local ctx stored_type in
  local_set ctx v;
  local_get ctx n;
  numeric ctx Numeric_op.I32_wrap_i64;
  i32_const ctx shift;
  i32_const ctx (Item_layout.code layout);
  array_call ctx Runtime.new_array_routine;
  let a = new_local ctx kind in
  local_set ctx a;
  let i = new_typed_local ctx Value_type.I32 in
  i32_const ctx 0;
  local_set ctx i;
  let exit_label = Code.block ctx.code Block_type.Empty in
  let top = Code.loop ctx.code Block_type.Empty in
  local_get ctx i;
  local_get ctx n;
  numeric ctx Numeric_op.I32_wrap_i64;
  numeric ctx Numeric_op.I32_ge_u;
  Code.br_if ctx.code exit_label;
  item_address ctx ~array:a ~index:(Index_i32 i) layout;
  local_get ctx v;
  add ctx (Wasm_instr.Store (Item_layout.store layout ~offset:0));
  local_get ctx i;
  i32_const ctx 1;
  numeric ctx Numeric_op.I32_add;
  local_set ctx i;
  Code.br ctx.code top;
  Code.end_ ctx.code top;
  Code.end_ ctx.code exit_label;
  local_get ctx a

and spread_made ctx kind items =
  let layout = item_layout kind in
  let shift = Item_layout.shift layout in
  i32_const ctx 0;
  i32_const ctx shift;
  i32_const ctx (Item_layout.code layout);
  array_call ctx Runtime.new_array_routine;
  let a = new_local ctx kind in
  local_set ctx a;
  List.iter
    (fun item ->
      local_get ctx a;
      match item with
      | Single v ->
          item_value ctx kind v;
          array_call ctx (Item_layout.push_routine layout);
          add ctx Wasm_instr.Drop
      | Spread (operand, _) ->
          known ctx ~kind operand;
          texts_copied ctx kind;
          i32_const ctx shift;
          array_method_call ctx Array_methods.extended_routine)
    items;
  local_get ctx a

and compared_side ctx ~kind ~compared (side : expression) =
  match (side, compared) with
  | Text _, Some (union, tag) -> add ctx (Wasm_instr.I64_const (Int64.of_int (Union_facts.tag_number union tag)))
  | _ -> known ctx ~kind side

and object_made ctx kind parts =
  let parts = Union_facts.literal_parts (object_fields kind) parts in
  let values =
    Long_lists.map
      (fun part ->
        match part with
        | Field { key; value = v } ->
            let field = field_kind kind key in
            known ctx ~kind:field v;
            let l = new_local ctx field in
            local_set ctx l;
            (key, field, l)
        | Object_spread _ -> invalid_arg "Lower: a spread in an object")
      parts
  in
  object_built ctx kind values

and write_value ctx (w : write) : Value_kind.t option =
  let facts = ctx.shared.facts in
  let kind =
    match w with
    | Assign { target = To_member (receiver, key); operator = Set; value = stored; _ } when is_scalar_receiver ctx receiver ->
        let l, field = scalar_field ctx receiver key in
        known ctx ~kind:field stored;
        add ctx (Wasm_instr.Local_tee (Local_index.of_int l));
        Some field
    | Update { target = To_member (receiver, key); step; position; _ } when is_scalar_receiver ctx receiver ->
        let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Stepped _, _) -> true | _ -> false in
        let operator = match step with Increment -> Add | Decrement -> Subtract in
        let l, field = scalar_field ctx receiver key in
        local_get ctx l;
        known ctx ~kind:field (Number (1.0, Lexer.Integer, position));
        binary_applied ~divisor:None ctx field operator ~position ~is_wanted;
        add ctx (Wasm_instr.Local_tee (Local_index.of_int l));
        Some field
    | Assign { target = To_member (receiver, key); operator = Combine operator; value = right; position; _ } when is_scalar_receiver ctx receiver ->
        let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Compound _, _) -> true | _ -> false in
        let l, field = scalar_field ctx receiver key in
        local_get ctx l;
        (if field = Value_kind.Text then begin
           let a = piece_made ctx Value_kind.Text in
           let b = piece ctx right in
           pieces_joined ctx a b ~after:""
         end
         else begin
           known ctx ~kind:field right;
           binary_applied ~divisor:(Some right) ctx field operator ~position ~is_wanted
         end);
        add ctx (Wasm_instr.Local_tee (Local_index.of_int l));
        Some field
    | Assign { target = To_member (receiver, key); operator = Set; value = stored; _ } ->
        let kind = Option.get (Node_kinds.natural facts receiver) in
        known ctx ~kind receiver;
        let o = new_local ctx kind in
        local_set ctx o;
        let field = field_kind kind key in
        known ctx ~kind:field stored;
        let x = new_local ctx field in
        local_set ctx x;
        if is_held_root ctx receiver && owned_plan ctx field <> None then begin
          entries_address ctx o;
          field_loaded ctx field ~offset:(field_offset ctx kind key);
          part_dropped ctx field
        end;
        let old =
          if field = Value_kind.Text && String_counts.counting (counts ctx) then begin
            let old = new_local ctx field in
            entries_address ctx o;
            field_loaded ctx field ~offset:(field_offset ctx kind key);
            local_set ctx old;
            Some old
          end
          else None
        in
        entries_address ctx o;
        local_get ctx x;
        field_stored ctx field ~offset:(field_offset ctx kind key);
        Option.iter (fun old -> local_get ctx old; text_dropped ctx) old;
        local_get ctx x;
        Some field
    | Update { target = To_member (receiver, key); step; position; _ } ->
        let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Stepped _, _) -> true | _ -> false in
        let operator = match step with Increment -> Add | Decrement -> Subtract in
        let after = field_combined ctx ~receiver ~key operator (Number (1.0, Lexer.Integer, position)) ~position ~is_wanted in
        let field = field_kind (Option.get (Node_kinds.natural facts receiver)) key in
        local_get ctx after;
        Some field
    | Assign { target = To_member (receiver, key); operator = Combine operator; value = right; position; _ } ->
        let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Compound _, _) -> true | _ -> false in
        let after = field_combined ~site:w ctx ~receiver ~key operator right ~position ~is_wanted in
        local_get ctx after;
        Some (field_kind (Option.get (Node_kinds.natural facts receiver)) key)
    | Assign { target = To_index { receiver; key; _ }; operator = Set; value = stored; position; _ } ->
        item_stored ctx ~store:w ~receiver ~key ~stored ~position;
        Some (item_kind (array_kind facts receiver))
    | Assign _ | Update _ | Destructure _ -> invalid_arg "Lower: a write Lower_refusals refuses"
  in
  write_site_kept ctx w;
  kind

and field_combined ?site ctx ~receiver ~key operator right ~position ~is_wanted =
  let kind = Option.get (Node_kinds.natural ctx.shared.facts receiver) in
  known ctx ~kind receiver;
  let o = new_local ctx kind in
  local_set ctx o;
  let field = field_kind kind key in
  let offset = field_offset ctx kind key in
  entries_address ctx o;
  field_loaded ctx field ~offset;
  let before = new_local ctx field in
  local_set ctx before;
  let is_held : bool = field = Value_kind.Text && (match site with Some e -> String_counts.is_target_read_held (counts ctx) e | None -> false) in
  if is_held then begin local_get ctx before; text_shared ctx; add ctx Wasm_instr.Drop end;
  (if field = Value_kind.Text then begin
     let b = piece ctx right in
     pieces_joined ctx (Piece_text before) b ~after:""
   end
   else begin
     local_get ctx before;
     known ctx ~kind:field right;
     binary_applied ~divisor:(Some right) ctx field operator ~position ~is_wanted
   end);
  let after = new_local ctx field in
  local_set ctx after;
  let is_counted : bool = field = Value_kind.Text && String_counts.counting (counts ctx) in
  if is_counted && (match site with Some w -> write_site_holds ctx w | None -> false) then begin
    local_get ctx after;
    text_shared ctx;
    add ctx Wasm_instr.Drop
  end;
  let current =
    if is_held then begin
      let c = new_local ctx field in
      entries_address ctx o;
      field_loaded ctx field ~offset;
      local_set ctx c;
      c
    end
    else before
  in
  entries_address ctx o;
  local_get ctx after;
  field_stored ctx field ~offset;
  if is_counted then begin local_get ctx current; text_dropped ctx end;
  if is_held then begin local_get ctx before; text_dropped ctx end;
  after

and item_value ctx kind v =
  known ctx ~kind:(item_kind kind) v;
  if item_layout kind = Item_layout.Integer_doubles then numeric ctx Numeric_op.F64_convert_i64_s

and item_stored ctx ~store ~receiver ~key ~stored ~position =
  let kind = array_kind ctx.shared.facts receiver in
  let layout = item_layout kind in
  known ctx ~kind receiver;
  let a = new_local ctx kind in
  local_set ctx a;
  known ctx ~kind:Value_kind.Integer key;
  let i = new_local ctx Value_kind.Integer in
  local_set ctx i;
  let item = item_kind kind in
  known ctx ~kind:item stored;
  let x = new_local ctx item in
  local_set ctx x;
  let proved = Loop_spans.Access_table.find_opt ctx.proved_items (Store store) in
  if proved = None then item_trap_checked ctx position Trap.Stored ~array:a ~index:i;
  if is_held_root ctx receiver && layout = Item_layout.Values && owned_plan ctx item <> None then begin
    local_get ctx i;
    local_get ctx a;
    array_length ctx;
    numeric ctx Numeric_op.I64_lt_u;
    let label = Code.if_ ctx.code Block_type.Empty in
    item_address ?items:proved ctx ~array:a ~index:(Index_i64 i) layout;
    item_loaded ctx layout ~offset:0;
    part_dropped ctx item;
    Code.end_ ctx.code label
  end;
  let old =
    if item = Value_kind.Text && String_counts.counting (counts ctx) then begin
      let old = new_local ctx item in
      add ctx (Wasm_instr.I64_const 0L);
      local_set ctx old;
      local_get ctx i;
      local_get ctx a;
      array_length ctx;
      numeric ctx Numeric_op.I64_lt_u;
      let label = Code.if_ ctx.code Block_type.Empty in
      item_address ?items:proved ctx ~array:a ~index:(Index_i64 i) layout;
      item_loaded ctx layout ~offset:0;
      local_set ctx old;
      Code.end_ ctx.code label;
      Some old
    end
    else None
  in
  let writer : Item_stores.writer =
    { code = ctx.code;
      address = (fun () -> item_address ?items:proved ctx ~array:a ~index:(Index_i64 i) layout);
      push = (fun () -> array_call ctx (Item_layout.push_routine layout));
      append_guard =
        (match ctx.shared.frame_flag with
         | None when Program_facts.Write_table.mem ctx.shared.trapped_appends store ->
             invalid_arg "Lower: a trapped append lowered with no frame flag (start makes it before any code is lowered)"
         | Some flag when Program_facts.Write_table.mem ctx.shared.trapped_appends store ->
             Some
               (fun () ->
                 add ctx (Wasm_instr.Global_get (Global_index.of_int flag));
                 let during_frame = Code.if_ ctx.code Block_type.Empty in
                 Lower_traps.trap_called (emitter ctx) ~before:Item_stores.page_append_trap_text ~value:None ~after:"";
                 Code.end_ ctx.code during_frame)
         | _ -> None) }
  in
  Item_stores.stored writer layout ~proved:(proved <> None) ~array:a ~index:i ~value:x;
  Option.iter (fun old -> local_get ctx old; text_dropped ctx) old;
  local_get ctx x

and inline_made ctx kind item shift items =
  i32_const ctx (List.length items);
  i32_const ctx shift;
  i32_const ctx Arrays_runtime.words_code;
  array_call ctx Runtime.new_array_routine;
  let a = new_local ctx kind in
  local_set ctx a;
  List.iteri
    (fun i element ->
      match element with
      | Single v ->
          let s = slots ctx ~kind:item v in
          let at = new_typed_local ctx Value_type.I32 in
          item_address_shifted ctx ~array:a ~index:First_item shift;
          if i > 0 then (i32_const ctx (i lsl shift); numeric ctx Numeric_op.I32_add);
          local_set ctx at;
          item_slots_stored ctx ~at s
      | Spread _ -> invalid_arg "Lower: a spread in an inline array (Value_records keeps it objects)")
    items;
  local_get ctx a

and inline_stored ctx ~store ~receiver ~key ~stored ~position =
  let kind = array_kind ctx.shared.facts receiver in
  let item, shift = Option.get (inline_items ctx kind) in
  known ctx ~kind receiver;
  let a = new_local ctx kind in
  local_set ctx a;
  known ctx ~kind:Value_kind.Integer key;
  let i = new_local ctx Value_kind.Integer in
  local_set ctx i;
  let s = slots ctx ~kind:item stored in
  let at = new_typed_local ctx Value_type.I32 in
  (match Loop_spans.Access_table.find_opt ctx.proved_items (Store store) with
   | Some items -> item_address_shifted ~items ctx ~array:a ~index:(Index_i64 i) shift
   | None ->
       item_trap_checked ctx position Trap.Stored ~array:a ~index:i;
       local_get ctx i;
       local_get ctx a;
       array_length ctx;
       numeric ctx Numeric_op.I64_eq;
       let label = Code.if_ ctx.code Block_type.Empty in
       local_get ctx a;
       add ctx (Wasm_instr.I64_const 1L);
       i32_const ctx shift;
       array_call ctx Runtime.reserve_routine;
       local_get ctx a;
       numeric ctx Numeric_op.I32_wrap_i64;
       local_get ctx i;
       add ctx (Wasm_instr.I64_const 1L);
       numeric ctx Numeric_op.I64_add;
       add ctx (Wasm_instr.Store (Memory_access.store Memory_access.I64_store ~align:3 ~offset:Memory_layout.record_length_offset));
       Code.end_ ctx.code label;
       item_address_shifted ctx ~array:a ~index:(Index_i64 i) shift);
  local_set ctx at;
  item_slots_stored ctx ~at s

and item_trap_checked ctx position operation ~array ~index =
  let is_wanted (op : Trap.operation) : bool = op = Trap.Item_trap operation in
  match trap_found ctx position ~is_wanted with
  | Some trap -> Lower_traps.item_checked (emitter ctx) ctx.shared.census trap ~array ~index
  | None -> failwith "kava bug: an item's read or store with no trap proved"

and tested ctx e =
  let kind = number_or (value ctx e) in
  truth ctx kind

and piece ctx e = piece_made ctx (number_or (value ctx e))

and templated ctx parts expressions =
  match parts with
  | [] -> invalid_arg "Lower: a template with no text"
  | first :: rest ->
      string_constant ctx first;
      let acc = new_local ctx Value_kind.Text in
      local_set ctx acc;
      let made = ref false in
      List.iter2
        (fun e after ->
          let p = piece ctx e in
          (match p with
           | Piece_text _ -> pieces_joined ctx (Piece_text acc) p ~after
           | Piece_number x ->
               local_get ctx x; local_get ctx acc; string_constant ctx after;
               runtime_call ctx Runtime.number_joined_routine);
          if !made && String_counts.counting (counts ctx) then begin local_get ctx acc; text_dropped ctx end;
          made := true;
          local_set ctx acc)
        expressions rest;
      local_get ctx acc

and inlined_call ctx (plan : Inlining.plan) arguments ~(into : slots option) =
  let f = plan.copy.callee in
  let d = f.definition in
  let kinds = Array.of_list (Program_facts.parameter_kinds f) in
  let result = match f.signature with Some { result = Value shape; _ } -> Value_kind.of_shape shape | _ -> None in
  let parameter_kind i = if i < Array.length kinds then kinds.(i) else None in
  let bound =
    Long_lists.mapi
      (fun i ((argument : element), (planned : Inlining.argument)) ->
        let parameter = Binding.nth d.base i in
        match parameter_kind i, argument with
        | Some kind, Single a when Value_records.is_flat_binding ctx.shared.values parameter -> (
            match planned with
            | Aliased b when Value_records.is_flat_binding ctx.shared.values b -> (parameter, kind, `Flat (flat_slots ctx b))
            | Aliased _ | Fresh ->
                let copy = fresh_slots ctx kind in
                slots_copied ctx (slots ctx ~kind a) copy;
                (parameter, kind, `Flat copy)
            | Constant _ -> invalid_arg "Lower: a value record's parameter read as a constant")
        | Some kind, Single a -> (
            match planned with
            | Constant literal -> (parameter, kind, `Constant literal)
            | Aliased b -> (
                match B.find_opt ctx.locals b with
                | Some (index, _) -> (parameter, kind, `Local index)
                | None -> invalid_arg "Lower: an aliased argument with no local (Inlining.plan)")
            | Fresh -> known ctx ~kind a; (parameter, kind, `Fresh))
        | _ -> invalid_arg "Lower: an argument with no parameter kind")
      (Long_lists.combine arguments plan.arguments)
  in
  List.iter
    (fun (parameter, kind, bound_to) ->
      match bound_to with
      | `Flat s -> Constant_bindings.dropped ctx.constants parameter; B.replace ctx.flat parameter s
      | `Constant literal -> Constant_bindings.carry ctx.constants parameter { literal; kind }
      | `Local index -> Constant_bindings.dropped ctx.constants parameter; B.replace ctx.locals parameter (index, kind)
      | `Fresh ->
          Constant_bindings.dropped ctx.constants parameter;
          let l = new_local ctx kind in
          local_set ctx l;
          B.replace ctx.locals parameter (l, kind))
    (List.rev bound);
  let temporaries = ctx.temporaries and copy_depth = ctx.copy_depth in
  ctx.temporaries <- [];
  scope_entered ctx;
  ctx.copy_depth <- List.length ctx.owner_scopes;
  List.iter
    (fun (parameter, kind, bound_to) ->
      match bound_to with
      | `Fresh when kind = Value_kind.Text && String_counts.is_holding (counts ctx) parameter ->
          let l = fst (B.find ctx.locals parameter) in
          local_get ctx l;
          text_shared ctx;
          local_set ctx l;
          text_held ctx l
      | _ -> ())
    bound;
  let loops = ctx.loops and return_to = ctx.return_to and inline_context = ctx.inline_context in
  ctx.loops <- [];
  walk_event ctx Walk_holds.Copy_entered;
  ctx.inline_context <- plan.context;
  Trap_census.copy_entered ctx.shared.census;
  (match plan.copy.exit with
   | Falls_through ->
       ctx.return_to <- Copy_end { exit = None; kind = result; slots = into };
       List.iter (!copy_statement ctx) d.statements
   | Block ->
       let block_type =
         match result, into with
         | _, Some _ | None, None -> Block_type.Empty
         | Some k, None -> Block_type.Value (Kind_value_type.of_kind k)
       in
       let exit = Code.block ctx.code block_type in
       ctx.return_to <- Copy_end { exit = Some exit; kind = result; slots = into };
       List.iter (!copy_statement ctx) d.statements;
       if result <> None then add ctx Wasm_instr.Unreachable;
       Code.end_ ctx.code exit);
  Trap_census.copy_left ctx.shared.census;
  scope_left ctx;
  ctx.copy_depth <- copy_depth;
  ctx.temporaries <- temporaries;
  ctx.loops <- loops;
  walk_event ctx Walk_holds.Copy_left;
  ctx.return_to <- return_to;
  ctx.inline_context <- inline_context;
  if into <> None then None else result

let printed ctx arguments =
  match arguments with
  | [ Single (Text s) ] ->
      let text = s ^ "\n" in
      i32_const ctx (constant_address ctx.shared text);
      i32_const ctx (String.length text);
      runtime_call ctx (own_routine Runtime.write_all_routine)
  | [ Single e ] ->
      ignore (value ctx e);
      runtime_call ctx Runtime.print_routine
  | _ -> invalid_arg "Lower: print_line of other than one argument"

let scalar_bound ctx binding (v : expression) =
  match v, scalar_site ctx binding with
  | Object_lit (parts, _), Some n ->
      let kind = binding_kind_known ctx binding in
      let parts = Union_facts.literal_parts (object_fields kind) parts in
      List.iter
        (fun part ->
          match part with
          | Field { key; value = x } ->
              let l, field = site_field ctx n kind key in
              known ctx ~kind:field x;
              local_set ctx l
          | Object_spread _ -> invalid_arg "Lower: a spread in an object")
        parts
  | Name (_, Local _, _), Some _ -> ()
  | _ -> invalid_arg "Lower: a replaced object's binding given another value"

let scalar_slot ctx (slot : slot) =
  match slot with Local { binding; _ } when scalar_site ctx binding <> None -> Some binding | _ -> None

let combined ?(counted = false) ?(old_held = false) ctx place operator value_expression ~site ~position ~is_wanted =
  let kind = place_kind place in
  if kind = Value_kind.Text then begin
    place_read ctx place;
    let is_global : bool = counted && old_held in
    if is_global then text_shared ctx;
    let a = piece_made ctx Value_kind.Text in
    let b = piece ctx value_expression in
    pieces_joined ctx a b ~after:"";
    if is_global then begin local_get_piece ctx a; text_dropped ctx end;
    Option.iter (write_site_kept ctx) site;
    if counted then begin
      if (match site with Some w -> write_site_holds ctx w | None -> false) then text_shared ctx;
      counted_written ctx place
    end
    else place_written ctx place
  end
  else begin
  place_read ctx place;
  known ctx ~kind value_expression;
  binary_applied ~divisor:(Some value_expression) ctx kind operator ~position ~is_wanted;
  place_written ctx place
  end

type appended = Appended_value of expression | Appended_write

let appended_shape facts (w : write) =
  let is_text binding right : bool =
    Program_facts.binding_kind facts binding = Some Value_kind.Text && Node_kinds.natural facts right = Some Value_kind.Text
  in
  match w with
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set;
             value = Binary { operator = Add; left = Name (_, Local { binding = read; _ }, _); right; _ } as site; _ }
    when Binding.compare read binding = 0 && is_text binding right -> Some (Appended_value site, right)
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine Add; value = right; _ } when is_text binding right -> Some (Appended_write, right)
  | _ -> None

let appended_site ctx (w : write) =
  match ctx.shared.frees with
  | None -> None
  | Some frees -> (
      match appended_shape ctx.shared.facts w with
      | Some _ when String_counts.append_plan (counts ctx) w <> None -> None
      | Some (site, right) -> (
          let n = match site with Appended_value e -> Escapes.site_index frees.escapes e | Appended_write -> Escapes.write_site_index frees.escapes w in
          copy_answered ctx "Escapes.site_index" (n <> None);
          match n with
          | Some n when List.mem n ctx.freeable_now -> Some (n, right)
          | _ -> None)
      | None -> None)

let owner_given ctx binding right =
  let place = place_of_binding ctx binding in
  let kind = place_kind place in
  known ctx ~kind right;
  let fresh = new_local ctx kind in
  local_set ctx fresh;
  let is_given_back : bool =
    match right with
    | Call { callee = Member { receiver = Name (_, Local { binding = b; _ }, _); key = "filter" | "slice" | "toSorted" | "toReversed"; _ }; _ } ->
        Binding.compare b binding = 0
    | _ -> false
  in
  (match owned_plan ~family:(if is_given_back then Shallow else Deep) ctx kind with
   | None -> ()
   | Some plan ->
       let old = new_local ctx kind in
       place_read ctx place;
       local_set ctx old;
       walk_event ctx (Walk_holds.Owner_given { owner = binding; old; release = (fun () -> plan_released ctx plan); is_given_back }));
  local_get ctx fresh;
  place_written ctx place

let counted_append ctx (w : write) =
  match String_counts.append_plan (counts ctx) w, appended_shape ctx.shared.facts w, w with
  | Some { in_place = true; _ }, Some (_, right), Assign { target = To_name (_, slot, _); _ } -> Some (place_of_binding ctx (slot_binding slot), right)
  | _ -> None

let statement_write ctx (w : write) =
  match counted_append ctx w with
  | Some (place, right) ->
      place_read ctx place;
      known ctx ~kind:Value_kind.Text right;
      place_read ctx place;
      frees_call ctx Frees_runtime.append_routine;
      place_written ctx place
  | None ->
  match appended_site ctx w, w with
  | Some (n, right), Assign { target = To_name (_, slot, _); _ } ->
      let place = place_of_binding ctx (slot_binding slot) in
      let site_slot = site_local ctx.slots ctx n in
      place_read ctx place;
      known ctx ~kind:Value_kind.Text right;
      local_get ctx site_slot;
      frees_call ctx Frees_runtime.append_routine;
      add ctx (Wasm_instr.Local_tee (Local_index.of_int site_slot));
      place_written ctx place
  | _ ->
  match w with
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value = right; _ } when Value_records.is_flat_binding ctx.shared.values binding ->
      slots_copied ctx (slots ctx ~kind:(binding_kind_known ctx binding) right) (flat_slots ctx binding)
  | Assign { target = To_name (_, slot, _); operator = Set; value = right; _ } when scalar_slot ctx slot <> None ->
      scalar_bound ctx (Option.get (scalar_slot ctx slot)) right
  | Assign { target = To_name (_, slot, _); operator = Set; value = right; _ } when released_plan ctx (slot_binding slot) <> None ->
      owner_given ctx (slot_binding slot) right
  | Assign { target = To_name (_, slot, _); operator; value = right; position; _ } -> (
      let place = place_of_binding ctx (slot_binding slot) in
      match operator with
      | Set ->
          known ctx ~kind:(place_kind place) right;
          if is_counted_place ctx (slot_binding slot) place then counted_written ctx place else place_written ctx place
      | Combine op ->
          let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Compound _, _) -> true | _ -> false in
          let old_held = String_counts.is_target_read_held (counts ctx) w in
          combined ~counted:(is_counted_place ctx (slot_binding slot) place) ~old_held ctx place op right ~site:(Some w) ~position ~is_wanted
      | Logically _ -> invalid_arg "Lower: a logical assignment")
  | Update { target = To_name (_, slot, _); step; position; _ } ->
      let place = place_of_binding ctx (slot_binding slot) in
      combined ctx place (match step with Increment -> Add | Decrement -> Subtract) (Number (1.0, Lexer.Integer, position))
        ~site:None ~position ~is_wanted:is_stepped_trap
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value = stored; position; _ }
    when (match Node_kinds.natural ctx.shared.facts receiver with Some (Array _ as k) -> is_inline ctx k | _ -> false) ->
      inline_stored ctx ~store:w ~receiver ~key ~stored ~position
  | _ -> ( match write_value ctx w with Some _ -> add ctx Wasm_instr.Drop | None -> ())

let statement_expression ctx (e : expression) =
  match e with
  | Call { callee; arguments; _ } when Ast.is_print_line callee ->
      printed ctx arguments
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when Value_records.is_flat_result ctx.shared.values binding ->
      ignore (flat_lowered ctx ~kind:(Option.get (Program_facts.result_kind ctx.shared.facts binding)) e)
  | Call { callee = Member { receiver; key = "sort"; _ }; arguments = [ Single (Name (_, Local { binding; _ }, _)) ]; _ }
    when Program_facts.is_comparator ctx.shared.facts binding ->
      known ctx ~kind:(array_kind ctx.shared.facts receiver) receiver;
      add ctx (Wasm_instr.Call (Func_index.of_int (sort_index ctx.shared binding)))
  | _ -> (
      match value ctx e with
      | Some _ -> add ctx Wasm_instr.Drop
      | None -> ())

let with_frees ctx (s : statement) lower =
  let lower () = lower (); temporaries_dropped ctx in
  match ctx.shared.frees with
  | None -> lower ()
  | Some frees ->
      let freeable = Liveness.freeable_after frees.liveness s in
      copy_answered ctx "Liveness.freeable_after" (freeable <> []);
      let freed =
        List.filter_map
          (fun (n, is_freeable) ->
            if not is_freeable then None
            else
              let site = Escapes.site_of_index frees.escapes n in
              if not (Pass_reset.is_in_proved_loop frees.passes n || Scalar_sites.is_replaced_site frees.scalars n || Owned_frees.is_owner_held frees.owned n
                      || String_counts.is_taken frees.counts n)
              then Some (n, site.form)
              else None)
          freeable
      in
      if freed = [] then lower ()
      else begin
        ctx.freeable_now <- Long_lists.map fst freed;
        let appended = match s with Effect w -> Option.map fst (appended_site ctx w) | _ -> None in
        let freed = List.filter (fun (n, _) -> Some n <> appended) freed in
        ctx.moved <- Long_lists.map fst freed;
        lower ();
        List.iter
          (fun (n, form) ->
            let previous = site_local ctx.previous ctx n in
            slot_released ctx previous n form;
            add ctx (Wasm_instr.I64_const 0L);
            local_set ctx previous)
          freed;
        ctx.freeable_now <- [];
        ctx.moved <- []
      end

let pass_marked ctx (loop : statement) =
  match ctx.shared.frees with
  | Some frees when (let proved = Pass_reset.is_proved frees.passes loop in copy_answered ctx "Pass_reset.is_proved" proved; proved) ->
      frees_call ctx Frees_runtime.pass_mark_routine;
      let m = new_typed_local ctx Value_type.I64 in
      local_set ctx m;
      ctx.marks <- m :: ctx.marks;
      Some m
  | _ -> None

let pass_ended ctx = function
  | Some m -> local_get ctx m; frees_call ctx Frees_runtime.pass_end_routine; local_set ctx m
  | None -> ()

let pass_exited ctx = function
  | Some m -> local_get ctx m; frees_call ctx Frees_runtime.pass_exit_routine; ctx.marks <- List.tl ctx.marks
  | None -> ()

let floor_restored ctx =
  match List.rev ctx.marks with
  | m :: _ -> local_get ctx m; frees_call ctx Frees_runtime.pass_exit_routine
  | [] -> ()

let rec statement ctx (s : statement) =
  match s with
  | For_of ({ iterable; _ } as loop) when Unrolled_loops.plan ctx.shared.unrolled s = None -> (
      match Map_forms.walked ~kind_of:(Node_kinds.natural ctx.shared.facts) iterable with
      | Some (walk, collection) -> collection_walk ctx loop walk collection
      | None -> plain_statement ctx s)
  | _ -> plain_statement ctx s

and collection_walk ctx ({ pattern; body; labels; _ } : for_of_loop) (walk : Map_forms.walk) collection =
      let kind = Option.get (Node_kinds.natural ctx.shared.facts collection) in
      let w = maps_writer ctx in
      scope_entered ctx;
      known ctx ~kind collection;
      let r = new_local ctx kind and place = new_typed_local ctx Value_type.I32 and entry = new_typed_local ctx Value_type.I32 in
      local_set ctx r;
      temporaries_dropped ctx;
      i32_const ctx 0;
      local_set ctx place;
      walk_event ctx (Walk_holds.Loop_met collection);
      let target (t : Map_forms.target) =
        let binding = slot_binding t.slot in
        let place = place_of_binding ctx binding in
        (place, is_counted_place ctx binding place)
      in
      let written (place, counted) =
        if counted then begin
          text_shared ctx;
          counted_written ctx place;
          match place with Local_place (l, _) -> text_held ctx l | Global_place _ -> ()
        end
        else place_written ctx place
      in
      let key_target, value_target =
        match walk, Map_forms.named pattern, Map_forms.entry_targets pattern with
        | (Keys | Items), Some t, _ -> (Some (target t), None)
        | Values, Some t, _ -> (None, Some (target t))
        | Entries, _, Some (k, v) -> (Some (target k), Some (target v))
        | _ -> invalid_arg "Lower: a Map's walk Lower_refusals refuses"
      in
      let exit_label = Code.block ctx.code Block_type.Empty in
      let top = Code.loop ctx.code Block_type.Empty in
      Lower_maps.walk_step w kind ~record:r ~place ~entry ~exit:(fun () -> Code.br_if ctx.code exit_label) ~skip:(fun () -> Code.br_if ctx.code top);
      Option.iter (fun t -> Lower_maps.key_loaded w ~entry; written t) key_target;
      Option.iter (fun t -> local_get ctx entry; Lower_maps.value_loaded w kind; written t) value_target;
      let continue_label = Code.block ctx.code Block_type.Empty in
      ctx.loops <- { exit_label; continue_label = Some continue_label; labels; scope_depth = List.length ctx.owner_scopes } :: ctx.loops;
      walk_event ctx (Walk_holds.Loop_entered { iterable_value = r; depth = List.length ctx.loops });
      statement ctx body;
      ctx.loops <- List.tl ctx.loops;
      Code.end_ ctx.code continue_label;
      Code.br ctx.code top;
      Code.end_ ctx.code top;
      Code.end_ ctx.code exit_label;
      walk_event ctx Walk_holds.Loop_left;
      scope_left ctx

and plain_statement ctx (s : statement) =
  match s with
  | Expression e -> with_frees ctx s (fun () -> statement_expression ctx e)
  | Effect w -> with_frees ctx s (fun () -> statement_write ctx w; counters_stepped ctx w)
  | Declare (_, declarators) ->
      with_frees ctx s @@ fun () ->
      List.iter
        (fun (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, _)), Some init when Value_records.is_flat_binding ctx.shared.values binding ->
              slots_copied ctx (slots ctx ~kind:(binding_kind_known ctx binding) init) (flat_slots ctx binding)
          | Leaf (To_name (_, slot, _)), Some init when scalar_slot ctx slot <> None -> scalar_bound ctx (Option.get (scalar_slot ctx slot)) init
          | Leaf (To_name (_, slot, _)), Some init ->
              let place = place_of_binding ctx (slot_binding slot) in
              known ctx ~kind:(place_kind place) init;
              if is_counted_place ctx (slot_binding slot) place then begin
                counted_written ctx place;
                match place with Local_place (l, _) -> text_held ctx l | Global_place _ -> ()
              end
              else place_written ctx place;
              owner_declared ctx (slot_binding slot)
          | _ -> invalid_arg "Lower: a declaration Lower_refusals refuses")
        declarators
  | Function_declaration _ -> ()
  | If (test, Effect (Update { target = To_name (_, slot, _); step; position; _ }), Empty)
    when If_conversion.planned_step ctx.shared.facts ~constant_kind:(constant_kind ctx)
           ~is_target_local:(fun b -> not (is_global_binding ctx b)) s
         = Test_added ->
      tested ctx test;
      temporaries_dropped ctx;
      numeric ctx Numeric_op.I64_extend_i32_u;
      let c = new_local ctx Value_kind.Integer in
      local_set ctx c;
      let place = place_of_binding ctx (slot_binding slot) in
      place_read ctx place;
      local_get ctx c;
      binary_applied ~divisor:None ctx Value_kind.Integer (match step with Increment -> Add | Decrement -> Subtract) ~position ~is_wanted:is_stepped_trap;
      place_written ctx place
  | If (test, yes, no) ->
      tested ctx test;
      temporaries_dropped ctx;
      let label = Code.if_ ctx.code Block_type.Empty in
      statement ctx yes;
      (match no with Empty -> () | _ -> Code.else_ ctx.code label; statement ctx no);
      Code.end_ ctx.code label
  | While { test; body; order = Test_first; labels } ->
      loop ctx s ~labels ~test_first:(Some test) ~body ~update:None ~test_after:None
  | While { test; body; order = Test_after; labels } ->
      loop ctx s ~labels ~test_first:None ~body ~update:None ~test_after:(Some test)
  | For { init; test; update; body; labels; _ } ->
      statement ctx init;
      loop ctx s ~labels ~test_first:test ~body ~update ~test_after:None
  | Block_statement { statements; _ } ->
      scope_entered ctx;
      List.iter (statement ctx) statements;
      scope_left ctx
  | Return Undefined -> (
      match ctx.return_to with
      | Function_end -> owners_released_at_return ctx; floor_restored ctx; slots_released ctx; add ctx Wasm_instr.Return
      | Copy_end { exit; _ } -> copy_scopes_released ctx exit; Option.iter (Code.br ctx.code) exit)
  | Return e when (match ctx.return_to with Function_end -> ctx.flat_result <> None | Copy_end { slots; _ } -> slots <> None) -> (
      let kind = match ctx.return_to with Function_end -> ctx.result | Copy_end { kind; _ } -> kind in
      let kind = match kind with Some k -> k | None -> invalid_arg "Lower: slots returned from a void function" in
      let answered = slots ctx ~kind e in
      match ctx.return_to with
      | Function_end ->
          List.iter (fun (l, _) -> local_get ctx l) answered;
          owners_released_at_return ctx;
          floor_restored ctx;
          slots_released ctx;
          add ctx Wasm_instr.Return
      | Copy_end { exit; slots = into; _ } ->
          slots_copied ctx answered (Option.get into);
          copy_scopes_released ctx exit;
          Option.iter (Code.br ctx.code) exit)
  | Return e -> (
      let result = match ctx.return_to with Function_end -> ctx.result | Copy_end { kind; _ } -> kind in
      (match result with
       | Some kind -> known ctx ~kind e
       | None -> invalid_arg "Lower: a value returned from a void function");
      temporaries_dropped ctx;
      match ctx.return_to with
      | Function_end -> owners_released_at_return ctx; floor_restored ctx; slots_released ctx; add ctx Wasm_instr.Return
      | Copy_end { exit; _ } -> copy_scopes_released ctx exit; Option.iter (Code.br ctx.code) exit)
  | For_of { body; _ } when Unrolled_loops.plan ctx.shared.unrolled s <> None ->
      let plan = Option.get (Unrolled_loops.plan ctx.shared.unrolled s) in
      let had = Constant_bindings.carried_now ctx.constants plan.name in
      ctx.unrolled_copies <- ctx.unrolled_copies + 1;
      List.iteri
        (fun k item ->
          if k > 0 then Trap_census.copy_entered ctx.shared.census;
          Constant_bindings.carry ctx.constants plan.name { literal = item; kind = Value_kind.Integer };
          statement ctx body;
          if k > 0 then Trap_census.copy_left ctx.shared.census)
        plan.items;
      ctx.unrolled_copies <- ctx.unrolled_copies - 1;
      (match had with Some c -> Constant_bindings.carry ctx.constants plan.name c | None -> Constant_bindings.dropped ctx.constants plan.name)
  | For_of { pattern = Leaf (To_name (_, slot, _)); iterable; body; labels; _ }
    when (match Node_kinds.natural ctx.shared.facts iterable with Some (Array _) -> true | _ -> false) ->
      let kind = array_kind ctx.shared.facts iterable in
      let layout = item_layout kind in
      scope_entered ctx;
      known ctx ~kind iterable;
      let a = new_local ctx kind and place = new_typed_local ctx Value_type.I32 in
      local_set ctx a;
      temporaries_dropped ctx;
      i32_const ctx 0;
      local_set ctx place;
      let binding = slot_binding slot in
      let is_flat : bool = Value_records.is_flat_binding ctx.shared.values binding in
      let target = if is_flat then None else Some (place_of_binding ctx binding) in
      walk_event ctx (Walk_holds.Loop_met iterable);
      let mark = pass_marked ctx s in
      let exit_label = Code.block ctx.code Block_type.Empty in
      let top = Code.loop ctx.code Block_type.Empty in
      local_get ctx place;
      local_get ctx a; numeric ctx Numeric_op.I32_wrap_i64;
      record_load ctx Memory_access.I32_load ~align:2 ~offset:Memory_layout.record_length_offset;
      numeric ctx Numeric_op.I32_ge_u;
      Code.br_if ctx.code exit_label;
      (match inline_items ctx kind with
       | Some (item, shift) ->
           let at = new_typed_local ctx Value_type.I32 in
           item_address_shifted ctx ~array:a ~index:(Index_i32 place) shift;
           local_set ctx at;
           let s = item_slots_loaded ctx ~at item in
           (match target with
            | Some _ -> invalid_arg "Lower: a for-of name over an inline array that is no flat binding (a value record's loop name is a local)"
            | None -> slots_copied ctx s (flat_slots ctx binding))
       | None -> (
           item_address ctx ~array:a ~index:(Index_i32 place) layout;
           item_loaded ctx layout ~offset:0;
           match target with
           | Some target when is_counted_place ctx binding target ->
               text_shared ctx;
               counted_written ctx target;
               (match target with Local_place (l, _) -> text_held ctx l | Global_place _ -> ())
           | Some target -> place_written ctx target
           | None -> slots_copied ctx (unboxed ctx (item_kind kind)) (flat_slots ctx binding)));
      local_get ctx place; i32_const ctx 1; numeric ctx Numeric_op.I32_add; local_set ctx place;
      let continue_label = Code.block ctx.code Block_type.Empty in
      ctx.loops <- { exit_label; continue_label = Some continue_label; labels; scope_depth = List.length ctx.owner_scopes } :: ctx.loops;
      walk_event ctx (Walk_holds.Loop_entered { iterable_value = a; depth = List.length ctx.loops });
      statement ctx body;
      ctx.loops <- List.tl ctx.loops;
      Code.end_ ctx.code continue_label;
      pass_ended ctx mark;
      Code.br ctx.code top;
      Code.end_ ctx.code top;
      Code.end_ ctx.code exit_label;
      walk_event ctx Walk_holds.Loop_left;
      pass_exited ctx mark;
      scope_left ctx
  | For_of { pattern = Leaf (To_name (_, slot, _)); iterable; body; labels; _ } ->
      scope_entered ctx;
      known ctx ~kind:Value_kind.Text iterable;
      let s = new_local ctx Value_kind.Text and place = new_typed_local ctx Value_type.I32 in
      let character = new_local ctx Value_kind.Text in
      local_set ctx s;
      temporaries_dropped ctx;
      i32_const ctx 0;
      local_set ctx place;
      let target = place_of_binding ctx (slot_binding slot) in
      let exit_label = Code.block ctx.code Block_type.Empty in
      let top = Code.loop ctx.code Block_type.Empty in
      local_get ctx place;
      local_get ctx s; numeric ctx Numeric_op.I32_wrap_i64;
      add ctx (Wasm_instr.Load (Memory_access.load Memory_access.I32_load ~align:2 ~offset:String_layout.bytes_offset));
      numeric ctx Numeric_op.I32_ge_u;
      Code.br_if ctx.code exit_label;
      local_get ctx s; local_get ctx place;
      read_call ctx String_reads.character_routine;
      add ctx (Wasm_instr.Local_tee (Local_index.of_int character));
      if is_counted_place ctx (slot_binding slot) target then begin
        counted_written ctx target;
        match target with Local_place (l, _) -> text_held ctx l | Global_place _ -> ()
      end
      else place_written ctx target;
      local_get ctx place;
      local_get ctx character; numeric ctx Numeric_op.I32_wrap_i64;
      add ctx (Wasm_instr.Load (Memory_access.load Memory_access.I32_load ~align:2 ~offset:String_layout.bytes_offset));
      numeric ctx Numeric_op.I32_add;
      local_set ctx place;
      let continue_label = Code.block ctx.code Block_type.Empty in
      ctx.loops <- { exit_label; continue_label = Some continue_label; labels; scope_depth = List.length ctx.owner_scopes } :: ctx.loops;
      statement ctx body;
      ctx.loops <- List.tl ctx.loops;
      Code.end_ ctx.code continue_label;
      Code.br ctx.code top;
      Code.end_ ctx.code top;
      Code.end_ ctx.code exit_label;
      scope_left ctx
  | Break None -> (match ctx.loops with l :: _ -> jumped ctx l; Code.br ctx.code l.exit_label | [] -> invalid_arg "Lower: break")
  | Break (Some label) -> let l = labelled ctx label in jumped ctx l; Code.br ctx.code l.exit_label
  | Continue None -> (
      match List.find_opt (fun l -> l.continue_label <> None) ctx.loops with
      | Some ({ continue_label = Some c; _ } as l) -> jumped ctx l; Code.br ctx.code c
      | _ -> invalid_arg "Lower: continue")
  | Continue (Some label) -> (
      let l = labelled ctx label in
      match l.continue_label with
      | Some c -> jumped ctx l; Code.br ctx.code c
      | None -> invalid_arg "Lower: continue to a label of no loop")
  | Switch { discriminant; cases; _ } -> switched ctx discriminant cases
  | Empty -> ()
  | _ -> invalid_arg "Lower: a statement Lower_refusals refuses"

and labelled ctx label =
  match List.find_opt (fun l -> List.mem label l.labels) ctx.loops with
  | Some l -> l
  | None -> invalid_arg "Lower: a label of no loop"

and switched ctx discriminant cases =
  let facts = ctx.shared.facts in
  let kind = number_or (Node_kinds.arm_kind facts discriminant) in
  scope_entered ctx;
  known ctx ~kind discriminant;
  let d = new_local ctx kind in
  local_set ctx d;
  temporaries_dropped ctx;
  let exit_label = Code.block ctx.code Block_type.Empty in
  let count = List.length cases in
  let blocks = Array.make count exit_label in
  for k = count - 1 downto 0 do blocks.(k) <- Code.block ctx.code Block_type.Empty done;
  List.iteri
    (fun k (case : case) ->
      match case.test with
      | Some test -> (
          match Node_kinds.compared_kinds (Some kind) (Node_kinds.arm_kind facts test) with
          | Compared at ->
              local_get ctx d;
              if at = Value_kind.Number && kind = Value_kind.Integer then numeric ctx Numeric_op.F64_convert_i64_s;
              known ctx ~kind:at test;
              (match at with
               | Text -> runtime_call ctx Runtime.equal_routine
               | _ -> numeric ctx (comparison at Strict_equal));
              temporaries_dropped ctx;
              Code.br_if ctx.code blocks.(k)
          | Never_equal -> walked_dropped ctx test)
      | None -> ())
    cases;
  let rec default_at k = function
    | [] -> None
    | (case : case) :: rest -> if case.test = None then Some k else default_at (k + 1) rest
  in
  (match default_at 0 cases with Some k -> Code.br ctx.code blocks.(k) | None -> Code.br ctx.code exit_label);
  ctx.loops <- { exit_label; continue_label = None; labels = []; scope_depth = List.length ctx.owner_scopes } :: ctx.loops;
  List.iteri
    (fun k (case : case) ->
      Code.end_ ctx.code blocks.(k);
      List.iter (statement ctx) case.statements)
    cases;
  ctx.loops <- List.tl ctx.loops;
  Code.end_ ctx.code exit_label;
  scope_left ctx

and loop ctx s ~labels ~test_first ~body ~update ~test_after =
  let pass_proved = match ctx.shared.frees with Some frees -> Pass_reset.is_proved frees.passes s | None -> false in
  match if Loop_spans.Access_table.length ctx.proved_items = 0 && not pass_proved then Loop_spans.of_loop ~lays_out:Item_layout.is_laid_out ctx.shared.facts s else None with
  | None -> loop_placed ctx s ~labels ~test_first ~body ~update ~test_after
  | Some plan ->
      place_read ctx (place_of_binding ctx plan.index);
      add ctx (Wasm_instr.I64_const 0L);
      numeric ctx Numeric_op.I64_ge_s;
      List.iter
        (fun a ->
          known ctx ~kind:Value_kind.Integer plan.limit;
          place_read ctx (place_of_binding ctx a);
          array_length ctx;
          numeric ctx Numeric_op.I64_le_s;
          numeric ctx Numeric_op.I32_and)
        plan.arrays;
      let label = Code.if_ ctx.code Block_type.Empty in
      let items =
        Long_lists.map
          (fun a ->
            let l = new_typed_local ctx Value_type.I32 in
            place_read ctx (place_of_binding ctx a);
            numeric ctx Numeric_op.I32_wrap_i64;
            record_load ctx Memory_access.I32_load ~align:2 ~offset:Memory_layout.record_items_offset;
            local_set ctx l;
            (a, l))
          plan.arrays
      in
      List.iter
        (fun ((access : Loop_spans.access), a) ->
          let local = snd (List.find (fun (b, _) -> Binding.compare a b = 0) items) in
          match Loop_spans.Access_table.find_opt ctx.proved_items access with
          | Some had when had <> local ->
              let offset = match access with Read (Index { position; _ }) -> position.offset | Store w -> (Ast_places.write_place w).offset | Read _ -> -1 in
              failwith (Printf.sprintf "kava bug: the proved access at byte %d is one node with two arrays" offset)
          | Some _ | None -> Loop_spans.Access_table.replace ctx.proved_items access local)
        plan.accesses;
      Trap_census.copy_entered ctx.shared.census;
      loop_placed ctx s ~labels ~test_first ~body ~update ~test_after;
      Trap_census.copy_left ctx.shared.census;
      Loop_spans.Access_table.reset ctx.proved_items;
      Code.else_ ctx.code label;
      loop_placed ctx s ~labels ~test_first ~body ~update ~test_after;
      Code.end_ ctx.code label

and loop_placed ctx s ~labels ~test_first ~body ~update ~test_after =
  let entered = counters_entered ctx s in
  let mark = pass_marked ctx s in
  let exit_label = Code.block ctx.code Block_type.Empty in
  let top = Code.loop ctx.code Block_type.Empty in
  Option.iter (fun test -> tested ctx test; temporaries_dropped ctx; numeric ctx Numeric_op.I32_eqz; Code.br_if ctx.code exit_label) test_first;
  let continue_label = Code.block ctx.code Block_type.Empty in
  ctx.loops <- { exit_label; continue_label = Some continue_label; labels; scope_depth = List.length ctx.owner_scopes } :: ctx.loops;
  statement ctx body;
  ctx.loops <- List.tl ctx.loops;
  Code.end_ ctx.code continue_label;
  Option.iter
    (fun (u : loop_update) ->
      match u with
      | Stepped_by w -> statement_write ctx w; temporaries_dropped ctx; counters_stepped ctx w
      | Evaluated e -> statement_expression ctx e; temporaries_dropped ctx)
    update;
  pass_ended ctx mark;
  (match test_after with
   | Some test -> tested ctx test; temporaries_dropped ctx; Code.br_if ctx.code top
   | None -> Code.br ctx.code top);
  Code.end_ ctx.code top;
  Code.end_ ctx.code exit_label;
  pass_exited ctx mark;
  ctx.counters <- entered

and counters_entered ctx s =
  let before = ctx.counters in
  Option.iter
    (fun ({ step; counters } : Wrapped_remainders.loop_counters) ->
      List.iter
        (fun (w : Wrapped_remainders.counter) ->
          let magnitude = new_typed_local ctx Value_type.I64 and remainder = new_typed_local ctx Value_type.I64 in
          let n = new_typed_local ctx Value_type.I64 in
          known ctx ~kind:Value_kind.Integer w.divisor_read;
          local_set ctx n;
          add ctx (Wasm_instr.I64_const 0L);
          local_get ctx n;
          numeric ctx Numeric_op.I64_sub;
          local_get ctx n;
          local_get ctx n;
          add ctx (Wasm_instr.I64_const 0L);
          numeric ctx Numeric_op.I64_lt_s;
          add ctx Wasm_instr.Select;
          local_set ctx magnitude;
          local_get ctx magnitude;
          numeric ctx Numeric_op.I64_eqz;
          let label = Code.if_ ctx.code (Block_type.Value Value_type.I64) in
          add ctx (Wasm_instr.I64_const 0L);
          Code.else_ ctx.code label;
          known ctx ~kind:Value_kind.Integer w.index;
          local_get ctx magnitude;
          numeric ctx Numeric_op.I64_rem_s;
          Code.end_ ctx.code label;
          local_set ctx remainder;
          ctx.counters <- { step; divisor = w.divisor; magnitude; remainder } :: ctx.counters)
        counters)
    (Wrapped_remainders.loop_counters ctx.shared.wrapped s);
  before

and counters_stepped ctx (w : write) =
  List.iter
    (fun (c : counter) ->
      if c.step == w then begin
        add ctx (Wasm_instr.I64_const 0L);
        local_get ctx c.remainder;
        add ctx (Wasm_instr.I64_const 1L);
        numeric ctx Numeric_op.I64_add;
        add ctx (Wasm_instr.Local_tee (Local_index.of_int c.remainder));
        local_get ctx c.remainder;
        local_get ctx c.magnitude;
        numeric ctx Numeric_op.I64_eq;
        add ctx Wasm_instr.Select;
        local_set ctx c.remainder
      end)
    ctx.counters

let () = copy_statement := statement

type lowered = {
  parameters : Value_type.t list;
  results : Value_type.t list;
  locals : Value_type.t list;
  body : Wasm_instr.t array;
}

let finished ctx ~parameters =
  if ctx.result <> None then add ctx Wasm_instr.Unreachable
  else begin
    if not ctx.is_start then scopes_released ctx ~depth:0;
    slots_released ctx
  end;
  {
    parameters;
    results =
      (match ctx.flat_result, ctx.result with
       | Some kinds, _ -> Long_lists.map Kind_value_type.of_kind kinds
       | None, Some k -> [ Kind_value_type.of_kind k ]
       | None, None -> []);
    locals = List.rev ctx.local_types;
    body = Code.instructions ctx.code;
  }

let context ?flat_result shared ~is_start ~result ~next_local =
  { shared; code = Code.create (); locals = B.create 16; next_local; local_types = []; loops = []; result; is_start;
    slots = Hashtbl.create 8; released = []; fields = Hashtbl.create 8; previous = Hashtbl.create 8; freeable_now = []; moved = []; marks = [];
    return_to = Function_end; constants = Constant_bindings.carried_table (); proved_items = Loop_spans.Access_table.create 4; unrolled_copies = 0;
    flat = B.create 4; flat_result; counters = []; owner_scopes = [ [] ]; temporaries = []; copy_depth = 0; walk_holds = Walk_holds.create (); inline_context = Inlining.Cold }

let slots_made ctx ~owner =
  List.iter
    (fun (n, form) ->
      let slot = new_typed_local ctx Value_type.I64 in
      Hashtbl.replace ctx.slots n slot;
      ctx.released <- (slot, n, form) :: ctx.released)
    (List.rev (Hashtbl.find_all ctx.shared.released_sites owner))

let start shared (program : program) =
  let ctx = context shared ~is_start:true ~result:None ~next_local:0 in
  if Program_facts.Write_table.length shared.trapped_appends > 0 then begin
    shared.frame_flag <- Some (first_program_global + shared.global_count);
    shared.global_kinds <- Value_kind.Boolean :: shared.global_kinds;
    shared.global_count <- shared.global_count + 1
  end;
  List.iter (statement ctx) program.statements;
  Option.iter
    (fun flag ->
      i32_const ctx 1;
      add ctx (Wasm_instr.Global_set (Global_index.of_int flag)))
    shared.frame_flag;
  finished ctx ~parameters:[]

let top_function shared ~order (f : Program_facts.top_function) =
  let definition = f.definition in
  let kinds = Array.of_list (Program_facts.parameter_kinds f) in
  let result = match f.signature with Some { result = Value shape; _ } -> Value_kind.of_shape shape | _ -> None in
  let values = shared.values in
  let records = shared.facts.records in
  let parameter_slots =
    Long_lists.mapi
      (fun i _ ->
        match if i < Array.length kinds then kinds.(i) else None with
        | Some kind ->
            let binding = Binding.nth definition.base i in
            if Value_records.is_flat_binding values binding then (binding, kind, Some (Inline_layout.kinds records (object_fields kind)))
            else (binding, kind, None)
        | _ -> invalid_arg "Lower: a parameter with no kind")
      definition.parameters.names
  in
  let count = List.fold_left (fun n (_, _, s) -> n + match s with Some ks -> List.length ks | None -> 1) 0 parameter_slots in
  let flat_result =
    match result with
    | Some (Object fields) when Value_records.answers_slots values f -> Some (Inline_layout.kinds records fields)
    | _ -> None
  in
  let ctx = context ?flat_result shared ~is_start:false ~result ~next_local:count in
  ctx.inline_context <- Inlining.standalone_of_order shared.inlining order;
  slots_made ctx ~owner:definition.name;
  let next = ref 0 in
  let parameters =
    Long_lists.concat_map
      (fun (binding, kind, flat) ->
        match flat with
        | Some ks ->
            let s = Long_lists.map (fun k -> let i = !next in incr next; (i, k)) ks in
            B.replace ctx.flat binding s;
            Long_lists.map Kind_value_type.of_kind ks
        | None ->
            let i = !next in
            incr next;
            B.replace ctx.locals binding (i, kind);
            [ Kind_value_type.of_kind kind ])
      parameter_slots
  in
  List.iter (fun (binding, _, _) -> owner_declared ctx binding) parameter_slots;
  List.iter
    (fun (binding, kind, flat) ->
      if flat = None && kind = Value_kind.Text && String_counts.is_holding (counts ctx) binding then begin
        let l = fst (B.find ctx.locals binding) in
        local_get ctx l;
        text_shared ctx;
        local_set ctx l;
        text_held ctx l
      end)
    parameter_slots;
  List.iter (statement ctx) definition.statements;
  finished ctx ~parameters
