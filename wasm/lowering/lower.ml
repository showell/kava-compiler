(* The typed tree to wasm, one walk of each function's body (the wasm
   design's 3.1). It lowers exactly what Lower_refusals accepts; a form
   that check refuses is a bug here (invalid_arg).

   Evaluation order (the design's 3.9), the one rule: operands in source
   order, left to right; a callee's arguments in order; a compound
   assignment's target read before its right side. Nothing is hoisted.

   Locals and globals: a function's parameters are its first locals, in
   order; every other binding it declares gets one local of its kind when
   first met. A top-level binding a function names is a global (index 0 is
   the runtime's heap global), so functions read it; one no function names
   is `_start`'s local, in a module that frees (W8's Q1), else a global. A number literal's
   kind is typing's (Node_kinds.literal): an integer place's literal is an i64.const; an
   integer literal in a number's place is its double (known folds the widening).

   Strings (W5): a string is the runtime's (String_layout), a NaN-boxed
   i64; a module that uses one gets the heap. An array's or an object's
   growth frees the block it leaves (Program_module).

   Frees (W8's L3), in a module with no exports only: each allocation site
   whose value never leaves its function (Escapes: Local or Passed_down)
   keeps its newest value in a site local, from 0, and each `return` and a
   void function's falling end release it (Frees_runtime). `_start`'s are
   never released at its end: the run ends there. A site whose previous
   value Liveness.freeable_after lets its statement free (O2) has it
   released at the statement's end (with_frees); `s = s + x` and `s += x`
   of strings append in place there instead (appended_shape). A loop
   Pass_reset proves hands each pass's heap back at its jump back (a mark
   at its head, the floor put back at each exit), and no site inside one
   keeps a slot (pass_marked).

   Counted strings (String_counts; Frees_runtime's counts), in a module
   that frees: each string node's one action (share, a temporary dropped
   at its statement's end, a value held to its scope's end) applied in
   value (counted); a Holding local, a global and every store take a unit
   and drop their old value after the new one is written; a scope's end
   (scopes_released, with the owners) drops its Holding strings; a slot's
   block that holds strings is released through its Texts_only plan.

   Scalar replacement (W8's L5), in a module that frees: an object literal
   Scalar_sites replaces allocates nothing; its fields are locals and its
   bindings' uses read and write them (scalar_bound, scalar_field). Its site
   takes no slot, no free and no append.

   Inlined calls (W9): a call Inlining plans as a copy is lowered by
   inlined_call, the callee's own nodes walked again inside the caller
   (its returns to the copy's end, return_to); the callee is still lowered
   as itself too.

   Arrays and objects (W6): each a NaN-boxed i64 of the runtime's, an
   array's items laid out by its items' type (Item_layout), an object's
   entries in its field set's order (Record_layout); see their sections
   below. *)

open Ast

module B = Program_facts.Binding_table

(* The facts the frees read: where each site's value may go, and what is
   live after each statement. *)
type frees = { escapes : Escapes.t; liveness : Liveness.t; passes : Pass_reset.t; scalars : Scalar_sites.t; owned : Owned_frees.t; counts : String_counts.t }

(* A plan's family (Owned_release): an owner's deep walk, its shallow one
   (a give-back's record and items block only), or a slot's texts-only one
   (Escapes' release of a block that holds counted strings: the block and
   its own strings, never a child block). *)
type plan_family = Deep | Shallow | Texts_only

(* What the whole module's lowering shares: the facts, the functions'
   indexes, the runtime block's first index, the globals, the text
   constants and the runtime routines called. *)
type shared = {
  facts : Program_facts.t;
  start_index : int;  (* `_start`'s, just past the imports (Module_imports) *)
  runtime_first : int;
  globals : (int * Value_kind.t) B.t;
  mutable global_kinds : Value_kind.t list;  (* reversed, past the heap's *)
  mutable global_count : int;  (* global_kinds' length *)
  constants : Buffer.t;
  constant_addresses : (string, int) Hashtbl.t;
  string_addresses : (string, int) Hashtbl.t;  (* each string constant, laid out *)
  runtime_calls : (int, unit) Hashtbl.t;
  mutable reads_called : bool;  (* a String_reads routine is called *)
  mutable methods_called : bool;  (* a String_methods routine is called *)
  mutable array_methods_called : bool;  (* an Array_methods routine is called *)
  maps_called : bool array;  (* each Maps_runtime routine a code calls *)
  mutable arguments_called : bool;  (* process.argv is read *)
  mutable number_text_at : int option;  (* Number(s) is called: its stop text's address *)
  census : Trap_census.census;  (* each trap's outcome, as the checks are written *)
  frees : frees option;  (* the escape and liveness facts, in a module that frees; None with exports *)
  frees_called : bool array;  (* each Frees_runtime routine a code calls *)
  released_sites : (string, int * Escapes.form) Hashtbl.t;  (* a function's sites whose value never leaves it (find_all) *)
  boxed_kinds : (int, Value_kind.t) Hashtbl.t;  (* a Boxed site's number: its value record's kind (Value_records) *)
  inlining : Inlining.t;  (* which calls are written as copies (Inlining's decision) *)
  unrolled : Unrolled_loops.t;  (* which for-ofs are written once per item (Unrolled_loops' decision) *)
  values : Value_records.t;  (* which records are kept as slots (Value_records' decision) *)
  wrapped : Wrapped_remainders.t;  (* which loop index remainders are kept as counters (Wrapped_remainders' decision) *)
  owned_release : bool;  (* the module has an owner to release (Owned_frees): Owned_release's group is present *)
  plans : (Value_kind.t * plan_family, int) Hashtbl.t;  (* each owned plan's id, by its kind and its family *)
  plan_words : (int, int list) Hashtbl.t;  (* each plan's descriptor words (Owned_release's table) *)
  mutable plan_count : int;
}

(* The module's fixed indexes (Program_module's header): the imports
   (Module_imports, whose count gives `_start`'s index), then `_start`;
   global 0 the heap's next address, global 1 process.argv's array once
   made, the program's top-level bindings from 2. *)
let arguments_global = 1
let first_program_global = 2

(* Arguments' group, after the block, in every module: its two routines
   (stubs where unused), then String_reads' group where a code calls one. *)
let arguments_count = Array.length Arguments_runtime.names

let function_index (shared : shared) binding =
  match B.find_opt shared.facts.functions binding with
  | Some (order, _) -> shared.start_index + 1 + order
  | None -> invalid_arg "Lower: a call of no top-level function"

(* A comparator's two sort routines (Sort_runtime), just past the program's
   functions, two for each comparator in its order: sort, then merge. *)
let sort_index (shared : shared) binding =
  match B.find_opt shared.facts.comparators binding with
  | Some order -> shared.start_index + 1 + List.length shared.facts.function_order + (2 * order)
  | None -> invalid_arg "Lower: a sort of no lifted comparator"

let shared_of_facts facts ~census ~frees ~inlining ~unrolled ~values ~wrapped =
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
               if String_counts.is_slotted_site frees.counts ~passes:frees.passes ~scalars:frees.scalars ~owned:frees.owned n s then
                 Hashtbl.add by_owner s.owner (n, s.form))
             (Escapes.sites frees.escapes))
         frees;
       by_owner);
  }

(* A text's address among the constants, from Memory_layout.data_start,
   interned once. *)
let constant_address shared text =
  match Hashtbl.find_opt shared.constant_addresses text with
  | Some address -> address
  | None ->
      let address = Memory_layout.data_start + Buffer.length shared.constants in
      Buffer.add_string shared.constants text;
      Hashtbl.replace shared.constant_addresses text address;
      address

(* A string constant's boxed bits: laid out (String_layout.laid_out: its
   two counts, its UTF-8 bytes, zeros to 8) at an 8-aligned address among
   the constants, interned once. *)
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

(* A loop's or a switch's labels, innermost first in the context: where a
   `break` goes, where a `continue` goes (none for a switch, which a
   `continue` passes through to its loop), and the source's labels it
   carries, by their numbers (the parser's), for `break l` and
   `continue l`. *)
type loop_labels = { exit_label : Code.Label.t; continue_label : Code.Label.t option; labels : int list; scope_depth : int }

(* A for-of walking an owner (Owned_frees): its name, the walked value's
   local (None when the loop walks a part of the owner), the loop's depth
   in ctx.loops (its own entry counted), and its i32 flag local, set to 1
   only when a new value given to the owner inside the loop left the walked
   value unreleased (owner_given): only then is it this walk's to release
   (the code review's finding 1). *)
type walk = { walked : Binding.t; walked_local : int option; walk_depth : int; deferred : int option }

(* Where a `return` goes: out of the function (the floor put back, its
   slots released), or, inside an inlined copy (inlined_call), to the
   copy's end at the copy's result kind: a br out of its block, or nothing
   when it is the copy's last statement (Inlining's Falls_through). *)
type return_to = Function_end | Copy_end of { exit : Code.Label.t option; kind : Value_kind.t option; slots : (int * Value_kind.t) list option }

(* A counter Wrapped_remainders keeps, in the loop being lowered: its
   loop's step, its divisor, and its two locals, |n| and the remainder. *)
type counter = { step : expression; divisor : Binding.t; magnitude : int; remainder : int }

(* What a scope releases at its end: an owner, or a local holding a counted
   string (a Holding local, a held iterable or discriminant). *)
type scoped = Owner of Binding.t | Counted_text of int

type context = {
  shared : shared;
  code : Code.t;
  locals : (int * Value_kind.t) B.t;
  mutable next_local : int;
  mutable local_types : Value_type.t list;  (* reversed, past the parameters *)
  mutable loops : loop_labels list;
  result : Value_kind.t option;
  is_start : bool;  (* lowering `_start`, the top-level code *)
  slots : (int, int) Hashtbl.t;  (* a site's number: the local holding its newest value *)
  previous : (int, int) Hashtbl.t;  (* a site's number: the local its value before its newest waits in to be freed *)
  mutable freeable_now : int list;  (* the sites whose previous value the statement being lowered may free *)
  mutable marks : int list;  (* the enclosing proved loops' marks' locals, innermost first *)
  mutable moved : int list;  (* those freed at its end through [previous]: all but an in-place append's *)
  mutable released : (int * int * Escapes.form) list;  (* the slots each return and a void function's end release: each slot, its site and form *)
  fields : (int * string, int) Hashtbl.t;  (* a replaced site's number and key: its field's local (Scalar_sites) *)
  mutable return_to : return_to;
  constants : (expression * Value_kind.t) B.t;  (* a copy's parameters read as their call's literal (Inlining's Constant) *)
  proved_items : int Program_facts.Node_table.t;  (* inside a fast copy (Loop_spans): each proved access (its node, physically), its array's items-address local *)
  mutable unrolled_copies : int;  (* how many unrolled for-ofs' copies (Unrolled_loops) enclose the code being lowered *)
  flat : (int * Value_kind.t) list B.t;  (* a flat binding's slots: its locals, in Inline_layout's order (Value_records) *)
  flat_result : Value_kind.t list option;  (* the slots' kinds of a function that answers a value record's slots *)
  mutable inline_context : Inlining.context;  (* the context of the body being lowered, its own or a copy's (Inlining's plans) *)
  mutable counters : counter list;  (* the enclosing loops' counters (Wrapped_remainders), innermost first *)
  mutable owner_scopes : scoped list list;  (* what each open scope releases at its end, innermost first: its owners (Owned_frees), its Holding strings (String_counts) *)
  mutable temporaries : int list;  (* the statement's owned temporaries (String_counts' Drop_after), dropped at its end, newest first *)
  mutable copy_depth : int;  (* inside an inlined copy, the scopes open at its entry (a copy's return releases those past it) *)
  mutable walks : walk list;  (* the for-ofs walking an owner around the code, innermost first *)
}

let add ctx instruction = Code.add ctx.code instruction

(* Inside an inlined copy the frees' facts answer nothing: Inlining
   refuses a function that owns a site or holds a proved loop; and inside
   an unrolled for-of's copies neither: Unrolled_loops refuses a body any
   of them answers for. One that answers there is a bug, stopped here, at
   each of the five lookups:
   site_kept and appended_site (Escapes.site_index), scalar_site
   (Scalar_sites.site_of_binding), with_frees (Liveness.freeable_after)
   and pass_marked (Pass_reset.is_proved). *)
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

(* The frees' group (Frees_runtime), just past Arguments', in every module. *)
let frees_first shared = shared.runtime_first + Runtime.count + arguments_count

let frees_call ctx index =
  ctx.shared.frees_called.(index) <- true;
  (* The group's own calls: append drops, texts_shared shares. *)
  if index = Frees_runtime.append_routine then ctx.shared.frees_called.(Frees_runtime.text_dropped_routine) <- true;
  if index = Frees_runtime.texts_shared_routine then ctx.shared.frees_called.(Frees_runtime.text_shared_routine) <- true;
  add ctx (Wasm_instr.Call (Func_index.of_int (frees_first ctx.shared + index)))

(* Owned_release's group of one, just past the frees' in a module with an
   owner (decided before any code is lowered), then the groups below. *)
let release_first shared = frees_first shared + Frees_runtime.count
let groups_first shared = release_first shared + if shared.owned_release then Owned_release.count else 0

(* A String_reads routine (charCodeAt, indexOf, a for-of's character): its
   group follows the frees' (and Owned_release's), in a module whose codes
   call one. *)
let read_call ctx index =
  ctx.shared.reads_called <- true;
  add ctx (Wasm_instr.Call (Func_index.of_int (groups_first ctx.shared + index)))

(* A String_methods routine (trim, case, repeat, padEnd, replaceAll,
   split): its group follows String_reads', which a module calling one gets
   too, so the index is fixed; each routine may stop through the trap
   routine, marked called. *)
let method_call ctx index =
  ctx.shared.reads_called <- true;
  ctx.shared.methods_called <- true;
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + own_routine Runtime.trap_routine) ();
  add ctx (Wasm_instr.Call (Func_index.of_int (groups_first ctx.shared + Array.length String_reads.names + index)))

(* An Array_methods routine (an array's slice, a spread's copy, unshift's
   move, a boolean[]'s lastIndexOf): its group follows String_methods',
   which a module calling one gets too (and String_reads'), so the index is
   fixed. *)
let array_method_call ctx index =
  ctx.shared.reads_called <- true;
  ctx.shared.methods_called <- true;
  ctx.shared.array_methods_called <- true;
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + own_routine Runtime.trap_routine) ();
  add ctx
    (Wasm_instr.Call
       (Func_index.of_int
          (groups_first ctx.shared + Array.length String_reads.names + String_methods.count + index)))

(* A Maps_runtime routine: its group follows Array_methods', and a module
   calling one carries the groups before it (Program_module; each routine a
   stub where none calls it), so its index is fixed while the codes are
   lowered. Its bodies allocate and hash (allocate and
   high_product, marked called here). *)
let maps_first shared = groups_first shared + Array.length String_reads.names + String_methods.count + Array_methods.count

let maps_call ctx offset =
  ctx.shared.maps_called.(offset) <- true;
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + Runtime.allocate_routine) ();
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + Runtime.own_offset + Runtime.high_product_routine) ();
  add ctx (Wasm_instr.Call (Func_index.of_int (maps_first ctx.shared + offset)))

(* An Arguments routine (process.argv's array, Number of a string), in its
   group just past the block. *)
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

(* What Lower_traps' checks need of this function. *)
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

(* The trap kava proved at [position] that [is_wanted] picks, recorded. *)
let trap_found ctx position ~is_wanted = Trap_census.found ctx.shared.census position ~is_wanted

let kept_recorded ctx position =
  match trap_found ctx position ~is_wanted:(function Trap.Kept _ -> true | _ -> false) with
  | Some trap -> Trap_census.kept ctx.shared.census trap
  | None -> ()

(* An inlined copy's parameter read as its call's literal (Inlining's
   Constant): its kind; None for any other binding. *)
let constant_kind ctx binding = Option.map snd (B.find_opt ctx.constants binding)

(* Whether the read [e] (the node itself) is one Loop_spans proved, in the
   fast copy being lowered. *)
let is_proved_read ctx (e : expression) : bool = Program_facts.Node_table.mem ctx.proved_items e

let binding_kind_known ctx binding =
  match Program_facts.binding_kind ctx.shared.facts binding with
  | Some kind -> kind
  | None -> invalid_arg "Lower: a binding with no kind"

type place = Local_place of int * Value_kind.t | Global_place of int * Value_kind.t

(* Whether [binding] lives in a global (place_of_binding's Global_place),
   asked without placing it: not a local yet, top-level, and not one the
   start function owns. *)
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

(* A step's own trap (`x++`, `x--`): the one test for it. *)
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

(* A top-level constant's kind as wasm writes it: an integer's whole value,
   or a number's; any other kind is read from its place. *)
let top_constant_kind ctx binding : Value_kind.t option =
  match Program_facts.binding_kind ctx.shared.facts binding, Constant_bindings.value ctx.shared.facts.constant_bindings binding with
  | Some Integer, Some value when Float.is_integer value -> Some Value_kind.Integer
  | Some Number, Some _ -> Some Value_kind.Number
  | _ -> None

let slot_binding = function Local { binding; _ } -> binding | _ -> invalid_arg "Lower: a name with no local slot"

(* A node's kind, or JavaScript's number for one with none of its own: a
   literal nothing settled, an operation of such literals alone, a
   conditional of them (Node_kinds.literal). *)
let number_or = function Some k -> k | None -> Value_kind.Number

(* The i32 of the value on the stack's truth, JavaScript's: a number is
   true unless 0, -0 or NaN. *)
let truth ctx kind =
  match (kind : Value_kind.t) with
  | Boolean -> ()
  | Text ->
      (* A string is true unless empty. *)
      runtime_call ctx Runtime.length_routine;
      add ctx (Wasm_instr.F64_const 0.0);
      numeric ctx Numeric_op.F64_gt
  | Integer -> add ctx (Wasm_instr.I64_const 0L); numeric ctx Numeric_op.I64_ne
  | Array _ | Object _ | Map _ | Set _ -> add ctx Wasm_instr.Drop; i32_const ctx 1  (* an array or an object is always true *)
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
  (* An array's `===` is its identity: its boxed value. *)
  | (Array _ | Object _ | Map _ | Set _), Strict_equal -> I64_eq | (Array _ | Object _ | Map _ | Set _), Strict_not_equal -> I64_ne
  | _ -> invalid_arg "Lower: not a comparison"

(* The bitwise operators (LANGUAGE.md 2.3: i32s alone, never a trap), on
   the two i64s on the stack, each an i32 kava proved (or a literal, whose
   low 32 bits are ToInt32's of a whole number): each operand's low word
   taken, the i32 instruction applied (wasm, as JavaScript, shifts by the
   count's low 5 bits), and the word sign-extended back to an i64, but for
   `>>>`'s, which is read unsigned (kava types it an i64). *)
let bitwise ctx operator =
  (* The right's word first, kept, then the left's under it. *)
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

(* Whether [e] is a name the wasm carries as a constant where it is
   lowered: one bound to a whole literal (an unrolled copy's item, an
   inlined copy's Constant parameter: ctx.constants). The fact
   Narrow_division.planned reads for its guard; a literal divisor itself
   is its range's one value there, so it has no arm here. *)
let is_carried_constant ctx (e : expression) : bool =
  match e with
  | Name (_, Local { binding; _ }, _) -> (match B.find_opt ctx.constants binding with Some (Number (f, _, _), _) -> Float.is_integer f | _ -> false)
  | _ -> false

(* [left op right] of [kind] on the stack, the right just pushed; an
   integer operation checked by the trap kava proved at [position] that
   [is_wanted] picks (its operator's, or its compound assignment's or
   step's), when there is one. A division's [divisor], the right's
   expression, says whether the wasm carries it as a constant. *)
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

(* The strings: a value joined into a string is a piece, held in a local:
   a string, or a number (an integer as its exact double, JavaScript's
   text of both being the same), or a boolean as the constant "true" or
   "false". Joins follow `+`'s order, left then right. *)
type piece = Piece_text of int | Piece_number of int

let local_set ctx n = add ctx (Wasm_instr.Local_set (Local_index.of_int n))
let local_get ctx n = add ctx (Wasm_instr.Local_get (Local_index.of_int n))

(* The value of [kind] on the stack, made a piece. *)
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

(* A text piece's local, pushed. *)
let local_get_piece ctx = function Piece_text l | Piece_number l -> local_get ctx l

(* [left] ++ [right] ++ [after] (a constant), a string on the stack. *)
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

(* A string comparison of the two strings on the stack, as an i32. *)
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

(* Arrays (W6): an array is the runtime's (Arrays_runtime), a NaN-boxed
   i64 whose low 32 bits are its record's address; its items are laid out
   by its items' type (Item_layout). An access reloads the items' address
   from the record each time, never keeping it across a call: a push may
   move the items. *)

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

(* The length of the array on the stack, an i64: its record's first word. *)
let array_length ctx =
  numeric ctx Numeric_op.I32_wrap_i64;
  record_load ctx Memory_access.I64_load ~align:3 ~offset:Memory_layout.record_length_offset

(* An item's index, in a local: none (the first item), an i64 (a read's
   or a store's), or an i32 (a for-of's place). *)
type item_index = First_item | Index_i64 of int | Index_i32 of int

(* The address of the item at [index] of the array in local [array], as an
   i32, an index shifted by [shift] to its place: the one home of an item's
   place (an inline array's items, Inline_layout.item_shift, included). *)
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

(* The item at the address on the stack, [offset] past it, as its kind. *)
let item_loaded ctx layout ~offset =
  add ctx (Wasm_instr.Load (Item_layout.load layout ~offset));
  if layout = Item_layout.Integer_doubles then numeric ctx Numeric_op.I64_trunc_sat_f64_s

(* Objects (W6): an object is the runtime's (Objects_runtime), a NaN-boxed
   i64 whose low 32 bits are its record's address; its entries, 16 bytes
   each (a key's address, then the value), sit in its record's field set's
   order (Record_layout). A field's value takes 8 bytes as its kind stores
   it: a double, an i64 (an integer or a boxed value) or an i32 boolean.
   The entries' address is read from the record at each access: nothing
   grows an object after its literal, but one rule is kept for both. *)

let object_fields (kind : Value_kind.t) =
  match kind with Object fields -> fields | _ -> invalid_arg "Lower: the fields of no object"

let field_kind kind key =
  match Option.bind (List.assoc_opt key (object_fields kind)) Value_kind.of_shape with
  | Some k -> k
  | None -> invalid_arg ("Lower: no field " ^ key)

(* The value's offset from the entries' address, for [key] of [kind]. *)
let field_offset ctx kind key =
  (Record_layout.index ctx.shared.facts.records (object_fields kind) key * Memory_layout.entry_bytes) + 8

(* The entries' address of the object in local [o], as an i32. *)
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

(* Site [n]'s slot, or its previous value's local, made on first need. *)
let site_local table ctx n =
  match Hashtbl.find_opt table n with
  | Some l -> l
  | None -> let l = new_typed_local ctx Value_type.I64 in Hashtbl.replace table n l; l

(* The value of the site [e] just made, on the stack, kept in its slot when
   it has one. A site the statement frees the previous value of (O2) first
   moves its slot's value to its [previous] local, which the statement's
   end frees and sets to 0: a site that didn't run there leaves 0, which
   no release frees. *)
let site_kept ctx (e : expression) =
  match ctx.shared.frees with
  | None -> ()
  | Some frees -> (
      let site = Escapes.site_index frees.escapes e in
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
              (* A string site's slot that no Borrowed local names drops its
                 old value as it takes the new (String_counts). *)
              (match Escapes.site_at frees.escapes e with
               | Some site when String_counts.is_text_form site.form && String_counts.is_slot_dropping frees.counts n ->
                   add ctx (Wasm_instr.Local_get (Local_index.of_int slot));
                   add ctx (Wasm_instr.Numeric Numeric_op.I32_wrap_i64);
                   ctx.shared.frees_called.(Frees_runtime.text_dropped_routine) <- true;
                   add ctx (Wasm_instr.Call (Func_index.of_int (frees_first ctx.shared + Frees_runtime.text_dropped_routine)))
               | _ -> ());
              add ctx (Wasm_instr.Local_tee (Local_index.of_int slot))
          | None -> ())
      | None -> ())

(* A boxed value's nested records' blocks, held in [o]'s fields (a value
   record's [kind]), each released, theirs first: slots_boxed made each
   fresh, and a field of one read into a place that holds an object is
   copied (Value_records), so no other value holds them. *)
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


(* Scalar replacement (Scalar_sites decides; W8's L5): a replaced literal's
   bindings have no local of their own; each field of its site is a local of
   the field's kind, made on first need, and the literal sets them. *)

(* The replaced site whose objects [binding] holds, or None. *)
let scalar_site ctx binding =
  match ctx.shared.frees with
  | Some frees ->
      let site = Scalar_sites.site_of_binding frees.scalars binding in
      copy_answered ctx "Scalar_sites.site_of_binding" (site <> None);
      site
  | None -> None

(* [receiver]'s replaced site and its binding, when it names a replaced
   literal's binding. *)
let scalar_receiver ctx (receiver : expression) =
  match receiver with
  | Name (_, Local { binding; _ }, _) -> Option.map (fun n -> (n, binding)) (scalar_site ctx binding)
  | _ -> None

let is_scalar_receiver ctx receiver : bool = scalar_receiver ctx receiver <> None

(* Field [key] of site [n], whose objects have [kind]: its local and the
   field's kind. *)
let site_field ctx n kind key =
  let field = field_kind kind key in
  match Hashtbl.find_opt ctx.fields (n, key) with
  | Some l -> (l, field)
  | None -> let l = new_local ctx field in Hashtbl.replace ctx.fields (n, key) l; (l, field)

let scalar_field ctx receiver key =
  match scalar_receiver ctx receiver with
  | Some (n, binding) -> site_field ctx n (binding_kind_known ctx binding) key
  | None -> invalid_arg "Lower: a field of no replaced object"

(* Value records (Value_records decides; Inline_layout lays out): a flat
   binding is its slots, locals of its fields' kinds made on first need; a
   value is boxed (an object made from slots) where a place holds an object
   and unboxed (its fields loaded into new locals) where an object meets a
   flat place. Both are copies, exact for a value. *)

type slots = (int * Value_kind.t) list

let is_value ctx (kind : Value_kind.t) : bool = Value_records.is_value_kind ctx.shared.values (Some kind)

(* New locals for a value of [kind]'s slots. *)
let fresh_slots ctx kind : slots =
  Long_lists.map (fun k -> (new_local ctx k, k)) (Inline_layout.kinds ctx.shared.facts.records (object_fields kind))

(* A flat binding's slots, made on first need. *)
let flat_slots ctx binding : slots =
  match B.find_opt ctx.flat binding with
  | Some s -> s
  | None ->
      let s = fresh_slots ctx (binding_kind_known ctx binding) in
      B.replace ctx.flat binding s;
      s

(* [src]'s values into [dst]'s locals, slot by slot. *)
let slots_copied ctx (src : slots) (dst : slots) =
  if src != dst then begin
    (* A source slot that is another slot of the destination (`pair = { a:
       pair.b, b: pair.a }`) is read before any is written: all through new
       locals. *)
    let crosses = List.exists2 (fun (s, _) (d, _) -> s <> d && List.exists (fun (x, _) -> x = s) dst) src dst in
    let src =
      if not crosses then src
      else Long_lists.map (fun (s, k) -> let t = new_local ctx k in local_get ctx s; local_set ctx t; (t, k)) src
    in
    List.iter2 (fun (s, _) (d, _) -> if s <> d then (local_get ctx s; local_set ctx d)) src dst
  end

(* Field [key]'s slots among a value of [kind]'s [slots]. *)
let field_slots ctx kind key (slots : slots) : slots =
  let start, n = Inline_layout.field_range ctx.shared.facts.records (object_fields kind) key in
  List.filteri (fun i _ -> i >= start && i < start + n) slots

(* The object of [kind] on the stack, its fields loaded into new locals, a
   nested value record's fields in its place: its slots. *)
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

(* A new object of [kind] (the runtime's new object, with room for the
   field set's entries), each entry's key and each value (a key, its
   field's kind and the local holding it) at its field's place
   (Record_layout). Left on the stack. *)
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

(* A value of [kind] boxed from its [slots]: a nested value record's
   object made first, from its own. Left on the stack. *)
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

(* Inline arrays (Value_records' rule 6): an array of value records whose
   items are their slots in its own memory, each slot 8 bytes at its
   place among the item's (Inline_layout.item_shift: a power of two). Its
   block's kind code is I64Words' (raw: no item is a pointer), so Arrays'
   new, reserve and slice move its items by the shift as they move words. *)

(* An array kind's items' kind and shift, when the array is inline. *)
let inline_items ctx (kind : Value_kind.t) =
  if not (Value_records.is_inline_array ctx.shared.values (Some kind)) then None
  else
    match kind with
    | Array (Kava_types.Record fields) -> Some (Value_kind.Object fields, Inline_layout.item_shift ctx.shared.facts.records fields)
    | _ -> None

let is_inline ctx kind : bool = inline_items ctx kind <> None

(* A slot's load and store, [offset] bytes past the address on the stack. *)
let slot_access (kind : Value_kind.t) =
  match kind with
  | Number -> (Memory_access.F64_load, Memory_access.F64_store, 3)
  | Integer -> (Memory_access.I64_load, Memory_access.I64_store, 3)
  | Boolean -> (Memory_access.I32_load, Memory_access.I32_store, 2)
  | Text | Array _ | Object _ | Map _ | Set _ -> invalid_arg "Lower: a slot of no scalar kind"

(* The item at the i32 address in local [at], its slots loaded into new
   locals. *)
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

(* Whether [e] is an inline array's item, or a field of one at any depth
   (`xs[i].position`): a field read of it loads that field's slots alone. *)
let rec is_inline_chain ctx (e : expression) : bool =
  match e with
  | Index { receiver; _ } -> (match Node_kinds.natural ctx.shared.facts receiver with Some (Array _ as k) -> is_inline ctx k | _ -> false)
  | Member { receiver; _ } -> is_inline_chain ctx receiver
  | _ -> false

(* [slots] stored at the item whose i32 address is in local [at]. *)
let item_slots_stored ctx ~at (slots : slots) =
  List.iteri
    (fun k (l, slot_kind) ->
      let _, store, align = slot_access slot_kind in
      local_get ctx at;
      local_get ctx l;
      add ctx (Wasm_instr.Store (Memory_access.store store ~align ~offset:(8 * k))))
    slots

(* The array in local [a] made one item longer (Arrays' reserve, then its
   length), the new item's i32 address left in local [at]; the new length,
   an i64, in [length]. *)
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

(* The statement walk (below, after the expressions it calls), for an
   inlined copy's body, an expression's one way into it: set once, at this
   module's start, after statement is defined. *)
(* ---- Owned frees (Owned_frees, Owned_release; the owned-frees design). ---- *)

(* The plan of a value of [kind] an owner releases (Owned_release's table):
   None for a kind that owns no block (a scalar, a string). A record's owned
   fields, an array's items (none when they own no block: scalars, inline
   value records), a Map's values, a counted string dropped (text_plan); a
   Map's strings are its texts word's. Its [family]: Deep, an owner's;
   Shallow, an array whose items another array holds (a rule-8 give-back,
   `xs = xs.filter(...)`): its record and items block, and its own units
   of counted strings; Texts_only, a
   slot's block that holds strings (Escapes' release): the block and its
   own strings, never a child block. Interned by kind and family before its
   children, so a recursive type's plan names itself. *)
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
          (* A child's plan: a counted string's text_plan (but in a
             give-back, whose new array keeps the items), an owner's deep
             child, else none. *)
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
                (* A give-back's new array took its own unit of each string
                   (a slice shares them), so its old one drops them too. *)
                let items =
                  if inline_items ctx kind <> None || item_layout kind <> Item_layout.Values then Owned_release.leaf_plan
                  else if family = Shallow && item_kind kind <> Value_kind.Text then Owned_release.leaf_plan
                  else Option.value ~default:Owned_release.leaf_plan (child (item_kind kind))
                in
                [ Owned_release.array_form; items ]
            | Map (_, value) ->
                (* A Map's strings are its texts word's (Maps_runtime). *)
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

(* The boxed value on the stack released by [plan] (Owned_release). *)
let plan_released ctx plan =
  numeric ctx Numeric_op.I32_wrap_i64;
  i32_const ctx plan;
  Hashtbl.replace ctx.shared.runtime_calls (ctx.shared.runtime_first + Runtime.allocate_routine) ();
  add ctx (Wasm_instr.Call (Func_index.of_int (release_first ctx.shared)))

(* Whether [binding] is an owner this code releases: an owner (Owned_frees)
   of a kind that owns a block, kept in a place of its own (not a value
   record's slots), and not a top-level one a function names (the
   function reads it there; the review's finding 2, belt and braces). *)
let released_plan ctx binding : int option =
  match ctx.shared.frees with
  | Some frees when Owned_frees.is_owner frees.owned binding
                    && not (Value_records.is_flat_binding ctx.shared.values binding)
                    && not (B.mem ctx.shared.facts.top_level binding && Escapes.is_named_by_a_function frees.escapes binding) ->
      owned_plan ctx (binding_kind_known ctx binding)
  | _ -> None

(* An owner's value released and its place set to 0, so a later release of
   it (another way out, a handover's zero) finds nothing. *)
let owner_released ctx binding =
  match released_plan ctx binding with
  | None -> ()
  | Some plan ->
      let place = place_of_binding ctx binding in
      place_read ctx place;
      plan_released ctx plan;
      add ctx (Wasm_instr.I64_const 0L);
      place_written ctx place

(* ---- Counted strings (String_counts; Frees_runtime's counts). ---- *)

let counts ctx = match ctx.shared.frees with Some f -> f.counts | None -> String_counts.none

(* The string on the stack (a boxed i64) given one holder more; its value
   stays. *)
let text_shared ctx = frees_call ctx Frees_runtime.text_shared_routine

(* The string on the stack given one holder fewer (its block freed with the
   last); nothing stays. *)
let text_dropped ctx =
  numeric ctx Numeric_op.I32_wrap_i64;
  frees_call ctx Frees_runtime.text_dropped_routine

(* The string in local [l] dropped and [l] set to 0, so a later drop of it
   (another way out of its scope, its next value) finds nothing. *)
let local_dropped ctx l =
  local_get ctx l;
  text_dropped ctx;
  add ctx (Wasm_instr.I64_const 0L);
  local_set ctx l

(* The statement's temporaries dropped (its end, String_counts' drop point
   for Drop_after: after an expression or a declaration, a test, an
   update, a return's value, a discriminant), oldest first. *)
let temporaries_dropped ctx =
  List.iter (local_dropped ctx) (List.rev ctx.temporaries);
  ctx.temporaries <- []

let scoped_released ctx = function Owner binding -> owner_released ctx binding | Counted_text l -> local_dropped ctx l

(* The owners and counted strings of every scope deeper than [depth]
   released (a way out of them: a break, a continue, a return), the scopes
   left open. *)
let scopes_released ctx ~depth =
  let open_scopes = List.length ctx.owner_scopes in
  List.iteri (fun i scoped -> if open_scopes - i > depth then List.iter (scoped_released ctx) scoped) ctx.owner_scopes

let scope_entered ctx = ctx.owner_scopes <- [] :: ctx.owner_scopes

(* A scope's falling end: what it holds released, newest first, the scope
   closed. *)
let scope_left ctx =
  match ctx.owner_scopes with
  | scoped :: outer -> List.iter (scoped_released ctx) scoped; ctx.owner_scopes <- outer
  | [] -> invalid_arg "Lower: a scope left that was never entered"

let scoped_declared ctx s =
  match ctx.owner_scopes with
  | scoped :: outer -> ctx.owner_scopes <- (s :: scoped) :: outer
  | [] -> invalid_arg "Lower: a scope's value declared outside every scope"

let owner_declared ctx binding = if released_plan ctx binding <> None then scoped_declared ctx (Owner binding)

(* A counted string held in local [l] until its scope's end. *)
let text_held ctx l = scoped_declared ctx (Counted_text l)

(* The one helper that applies a string node's action (String_counts) to
   its value on the stack: shared, kept for its statement's end, kept for
   its scope's end, or nothing. *)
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

(* The string[] on the stack, whose items a copy shares (a slice, a
   spread's source), each given one holder more; the array stays. *)
let texts_copied ctx (kind : Value_kind.t) =
  if kind = Value_kind.Array Kava_types.Text && String_counts.counting (counts ctx) then begin
    let t = new_typed_local ctx Value_type.I64 in
    add ctx (Wasm_instr.Local_tee (Local_index.of_int t));
    frees_call ctx Frees_runtime.texts_shared_routine;
    local_get ctx t
  end

(* Whether [binding]'s place counts its string: a Holding local
   (String_counts) or a string global. *)
let is_counted_place ctx binding (place : place) : bool =
  String_counts.counting (counts ctx)
  && place_kind place = Value_kind.Text
  && (match place with Global_place _ -> true | Local_place _ -> String_counts.is_holding (counts ctx) binding)

(* The string on the stack written to a counted place, its holder taken by
   the value's own action: the old value dropped after. *)
let counted_written ctx place =
  let fresh = new_typed_local ctx Value_type.I64 and old = new_typed_local ctx Value_type.I64 in
  local_set ctx fresh;
  place_read ctx place;
  local_set ctx old;
  local_get ctx fresh;
  place_written ctx place;
  local_get ctx old;
  text_dropped ctx

(* A string site's value held where it is made: a slot of this function, or
   a proved loop's pass (Pass_reset): a store of it takes a unit, never its
   own. *)
let site_holds ctx (e : expression) =
  match ctx.shared.frees with
  | Some f -> (
      match Escapes.site_index f.escapes e with
      | Some n -> Hashtbl.mem ctx.slots n || Pass_reset.is_in_proved_loop f.passes n
      | None -> false)
  | None -> false

(* The value in [slot], made by site [n] of [form], released. A Boxed
   value's nested blocks go with it, when the site ran (its slot not 0). *)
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
  (* A split's record and items; its pieces are left (no site of their own). *)
  | Array_literal | Split | Array_sliced -> i32_const ctx Memory_layout.inline_room; frees_call ctx Frees_runtime.release_record_routine
  (* An object's record; a boxed value's nested ones released above. *)
  | Object_literal | Boxed -> i32_const ctx Memory_layout.object_record_bytes; frees_call ctx Frees_runtime.release_record_routine
  | Collection -> maps_call ctx Maps_runtime.release_routine
  | Grown -> invalid_arg "Lower: a push's growth released"

(* Each slot released, before a `return` or a void function's end. *)
let slots_released ctx = List.iter (fun (slot, n, form) -> slot_released ctx slot n form) ctx.released


(* A for-of's walked value released when the loop leaves it (ITEM_LOANS A4:
   its free waits for the loop), only when the walk's flag says a new value
   given to the owner inside left it unreleased (owner_given): a value the
   loop walks that was handed over, released by its scope, or returned is
   no longer this walk's (the code review's finding 1). An open walk around
   it of the same value had its flag set by the same owner_given, so it
   releases the value at its own exit instead. *)
let walk_released ctx (w : walk) =
  match w.walked_local, w.deferred, released_plan ctx w.walked with
  | Some local, Some flag, Some plan ->
      let outer = List.filter (fun (o : walk) -> o != w && Binding.compare o.walked w.walked = 0 && o.walk_depth < w.walk_depth) ctx.walks in
      local_get ctx flag;
      List.iter
        (fun (o : walk) ->
          match o.walked_local with
          | Some l -> local_get ctx local; local_get ctx l; numeric ctx Numeric_op.I64_ne; numeric ctx Numeric_op.I32_and
          | None -> ())
        outer;
      let label = Code.if_ ctx.code Block_type.Empty in
      local_get ctx local;
      plan_released ctx plan;
      Code.end_ ctx.code label
  | _ -> ()

(* The walks a jump leaves (those deeper than [depth] in ctx.loops) given
   their deferred releases. *)
let walks_released ctx ~depth = List.iter (fun (w : walk) -> if w.walk_depth > depth then walk_released ctx w) ctx.walks

(* A loop's depth in ctx.loops, its own entry counted. *)
let loop_depth ctx (l : loop_labels) =
  let rec from_inner = function [] -> invalid_arg "Lower: a loop not open" | x :: rest -> if x == l then List.length rest + 1 else from_inner rest in
  from_inner ctx.loops

(* What a jump to loop [l] (a break out of it, a continue of it) releases:
   the owners of the scopes inside it and the walks of the loops inside it;
   [l]'s own walk's release runs at its exit (walk_left). *)
let jumped ctx (l : loop_labels) =
  scopes_released ctx ~depth:l.scope_depth;
  walks_released ctx ~depth:(loop_depth ctx l)

(* An inlined copy's return that jumps to its end: the scopes the copy
   opened released (its own outermost too; each place is set 0, so its
   falling end releases nothing twice). *)
let copy_scopes_released ctx (exit : Code.Label.t option) = if exit <> None then scopes_released ctx ~depth:(ctx.copy_depth - 1)

(* A return's releases: every open scope's owners and every walk's
   deferred release (a return leaves them all). *)
let owners_released_at_return ctx =
  scopes_released ctx ~depth:0;
  walks_released ctx ~depth:0

(* The flag a for-of over an owner's own name keeps (walk.deferred), made 0
   before the loop's blocks, so each time the loop is met it starts clear. *)
let walk_flag_made ctx (iterable : expression) : int option =
  match iterable with
  | Name (_, Local { binding; _ }, _) when released_plan ctx binding <> None ->
      let flag = new_typed_local ctx Value_type.I32 in
      i32_const ctx 0;
      local_set ctx flag;
      Some flag
  | _ -> None

(* A for-of's iterable that names an owner, or a part of one: the walk the
   loop records (its walked value in [local] and its flag [deferred] when
   the iterable is the owner's own name), after the loop's own entry in
   ctx.loops. *)
let walk_entered ?deferred ctx (iterable : expression) local : walk option =
  let rec root (e : expression) =
    match e with
    | Name (_, Local { binding; _ }, _) -> Some binding
    | Member { receiver; _ } | Index { receiver; _ } -> root receiver
    | Call { callee = Member { receiver; _ }; _ } -> root receiver
    | _ -> None
  in
  match root iterable with
  | Some binding when released_plan ctx binding <> None ->
      let walked_local = match iterable with Name _ -> Some local | _ -> None in
      let w = { walked = binding; walked_local; walk_depth = List.length ctx.loops; deferred = (match walked_local with Some _ -> deferred | None -> None) } in
      ctx.walks <- w :: ctx.walks;
      Some w
  | _ -> None

(* The loop's falling exit (and a break to it): the walk closed, then its
   deferred release. *)
let walk_left ctx = function
  | None -> ()
  | Some (w : walk) ->
      ctx.walks <- List.filter (fun (o : walk) -> o != w) ctx.walks;
      walk_released ctx w

(* Whether a store into [receiver] drops a part an owner owns: its root is
   an owner or an `inout` parameter (Owned_frees.is_held). *)
let is_held_root ctx (receiver : expression) : bool =
  let rec root (e : expression) =
    match e with
    | Name (_, Local { binding; _ }, _) -> Some binding
    | Member { receiver; _ } | Index { receiver; _ } -> root receiver
    | Call { callee = Member { receiver; _ }; _ } -> root receiver
    | _ -> None
  in
  match ctx.shared.frees, root receiver with
  | Some frees, Some binding -> Owned_frees.is_held frees.owned binding
  | _ -> false

(* The part a store drops (the design's release point 4, freed at the drop:
   the review's finding 4), on the stack as its boxed value: released by its
   kind's plan when it owns a block. *)
let part_dropped ctx (kind : Value_kind.t) =
  match owned_plan ctx kind with
  | Some plan -> plan_released ctx plan
  | None -> add ctx Wasm_instr.Drop

let copy_statement : (context -> statement -> unit) ref = ref (fun _ _ -> invalid_arg "Lower: copy_statement read before it is set")

(* Lowers [e], leaving its value; its kind, or None for a void call. *)
let rec value ctx (e : expression) : Value_kind.t option =
  let kind = lowered ctx e in
  site_kept ctx e;
  counted ctx e;
  kind

and lowered ctx (e : expression) : Value_kind.t option =
  match Map_forms.form ~kind_of:(Node_kinds.natural ctx.shared.facts) e with
  | Some (Method c) ->
      (* A held Map's value a set or a delete drops is released there. *)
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
  (* A value record boxed where its place holds an object (Value_records):
     its slots, then an object made from them. *)
  | _ when Value_records.is_boxed ctx.shared.values e ->
      let kind = Option.get (Value_records.record_kind ctx.shared.values e) in
      slots_boxed ctx kind (flat_lowered ctx ~kind e);
      Some kind
  | Number (f, _, _) -> (
      match Node_kinds.literal facts e with
      | Integer ->
          (* kava proves an integer literal whole; a fraction here is its
             bug, never truncated. *)
          if Float.of_int (Float.to_int f) <> f || Float.abs f > 9007199254740991.0 then
            failwith (Printf.sprintf "kava bug: the literal %h in an integer's place" f);
          add ctx (Wasm_instr.I64_const (Int64.of_float f)); Some Value_kind.Integer
      | _ -> add ctx (Wasm_instr.F64_const f); Some Value_kind.Number)
  | Text s -> string_constant ctx s; Some Value_kind.Text
  | Template (parts, expressions, _) -> templated ctx parts expressions; Some Value_kind.Text
  | Boolean b -> i32_const ctx (if b then 1 else 0); Some Value_kind.Boolean
  | Name ("NaN", Global _, _) -> add ctx (Wasm_instr.F64_const Float.nan); Some Value_kind.Number
  | Name ("Infinity", Global _, _) -> add ctx (Wasm_instr.F64_const Float.infinity); Some Value_kind.Number
  (* A copy's parameter bound to its call's literal (Inlining's Constant):
     the literal, at each read. *)
  | Name (_, Local { binding; _ }, _) when B.mem ctx.constants binding ->
      let literal, kind = B.find ctx.constants binding in
      known ctx ~kind literal;
      Some kind
  (* A top-level constant (Constant_bindings): its number, never its place's
     load. *)
  | Name (_, Local { binding; _ }, _) when Option.is_some (Constant_bindings.value facts.constant_bindings binding)
                                         && top_constant_kind ctx binding <> None ->
      let value = Option.get (Constant_bindings.value facts.constant_bindings binding) in
      (match top_constant_kind ctx binding with
       | Some Integer -> add ctx (Wasm_instr.I64_const (Int64.of_float value)); Some Value_kind.Integer
       | _ -> add ctx (Wasm_instr.F64_const value); Some Value_kind.Number)
  | Name (_, slot, position) ->
      let binding = slot_binding slot in
      let place = place_of_binding ctx binding in
      place_read ctx place;
      (* An owner's handover (Owned_frees): its value moves out here, so the
         owner's place is set to 0 and no release of it frees the value. *)
      (match ctx.shared.frees with
       | Some frees when Owned_frees.is_moved frees.owned binding position.offset && released_plan ctx binding <> None ->
           add ctx (Wasm_instr.I64_const 0L);
           place_written ctx place
       | _ -> ());
      Some (place_kind place)
  (* A scalar field of an inline item: that one slot, loaded. *)
  | Member { receiver; key; _ } when is_inline_chain ctx receiver ->
      let at, first, outer = inline_field ctx receiver in
      let start, _ = Inline_layout.field_range ctx.shared.facts.records (object_fields outer) key in
      let field = field_kind outer key in
      let load, _, align = slot_access field in
      local_get ctx at;
      record_load ctx load ~align ~offset:(8 * (first + start));
      Some field
  (* A field of a value record kept as slots: its slot. *)
  | Member { receiver; key; _ } when Value_records.is_flat_form ctx.shared.values receiver ->
      let kind = Option.get (Value_records.record_kind ctx.shared.values receiver) in
      let field = field_kind kind key in
      (match field_slots ctx kind key (slots ctx ~kind receiver) with
       | [ (l, _) ] -> local_get ctx l
       | _ -> invalid_arg "Lower: a value record's field read as one value");
      Some field
  (* A replaced object's field: its local. *)
  | Member { receiver; key; _ } when is_scalar_receiver ctx receiver ->
      let l, field = scalar_field ctx receiver key in
      local_get ctx l;
      Some field
  | Assign { target = To_member (receiver, key); operator = Set; value = stored; _ } when is_scalar_receiver ctx receiver ->
      let l, field = scalar_field ctx receiver key in
      known ctx ~kind:field stored;
      add ctx (Wasm_instr.Local_tee (Local_index.of_int l));
      Some field
  | Update { target = To_member (receiver, key); step; fixity; position; _ } when is_scalar_receiver ctx receiver ->
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Stepped _, _) -> true | _ -> false in
      let operator = match step with Increment -> Add | Decrement -> Subtract in
      let l, field = scalar_field ctx receiver key in
      local_get ctx l;
      let before = match fixity with Postfix -> let b = new_local ctx field in add ctx (Wasm_instr.Local_tee (Local_index.of_int b)); Some b | Prefix -> None in
      known ctx ~kind:field (Number (1.0, Lexer.Integer, position));
      binary_applied ~divisor:None ctx field operator ~position ~is_wanted;
      (match before with
       | Some b -> local_set ctx l; local_get ctx b
       | None -> add ctx (Wasm_instr.Local_tee (Local_index.of_int l)));
      Some field
  | Assign { target = To_member (receiver, key); operator = Combine operator; value = right; position; _ } when is_scalar_receiver ctx receiver ->
      (* The field read first, then the right side (the design's 3.9). *)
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
              (* An i64's negation never overflows: its check elided. *)
              Trap_census.recorded ctx.shared.census trap Trap_census.Elided;
              add ctx (Wasm_instr.I64_const 0L); known ctx ~kind operand; numeric ctx Numeric_op.I64_sub; Some Value_kind.Integer
          | None -> add ctx (Wasm_instr.I64_const 0L); known ctx ~kind operand; numeric ctx Numeric_op.I64_sub; Some Value_kind.Integer)
      | _ -> known ctx ~kind:Value_kind.Number operand; numeric ctx Numeric_op.F64_neg; Some Value_kind.Number)
  | Unary { operator = Plus; operand; _ } -> value ctx operand
  (* Math's constants, the doubles JavaScript's are, bit for bit. *)
  | Member { receiver = Name ("Math", Global _, _); key = ("PI" | "E") as key; _ } ->
      add ctx (Wasm_instr.F64_const (if key = "PI" then 0x1.921fb54442d18p+1 else 0x1.5bf0a8b145769p+1));
      Some Value_kind.Number
  (* process.argv: the runtime's array of strings (Arguments_runtime),
     made at its first read and kept in its global: WASI's argument 0
     twice, then the program's own, as node gives them. *)
  | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; _ } ->
      ctx.shared.arguments_called <- true;
      arguments_call ctx Arguments_runtime.array_routine;
      Some (Value_kind.Array Kava_types.Text)
  (* Number(s) of a string, js-x86's scoped meaning (Arguments_runtime):
     whitespace trimmed, empty text 0, a sign and up to 15 digits their
     number; any other text stops the run with the runtime's stop text, a
     string constant of the module's. *)
  (* String(n) of a number or an integer: its text, as `${n}` makes it
     (JavaScript's String(n) and template give one text for a number). *)
  (* A Map or a Set (Map_forms, Lower_maps): made at its typed place's kind,
     its methods, its size. *)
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
  (* `~x`: the i32's bits flipped, an i32 again. *)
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
  (* A comparison at the kind Node_kinds.compared gives (its one home):
     both sides at it, an integer widened beside a number; or, for kinds
     that are never equal, both walked in order for what they do and the
     known answer, `===` false and `!==` true (Lower_refusals refuses an
     order compared so). *)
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
  | Assign { target = To_member (receiver, key); operator = Set; value = stored; _ } ->
      let kind = Option.get (Node_kinds.natural facts receiver) in
      known ctx ~kind receiver;
      let o = new_local ctx kind in
      local_set ctx o;
      let field = field_kind kind key in
      known ctx ~kind:field stored;
      let x = new_local ctx field in
      local_set ctx x;
      (* A held record's field given a new value: its old value dropped. *)
      if is_held_root ctx receiver && owned_plan ctx field <> None then begin
        entries_address ctx o;
        field_loaded ctx field ~offset:(field_offset ctx kind key);
        part_dropped ctx field
      end;
      (* A counted string field: the old value dropped after the store (the
         new one took its holder by its own action). *)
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
  | Update { target = To_member (receiver, key); step; fixity; position; _ } ->
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Stepped _, _) -> true | _ -> false in
      let operator = match step with Increment -> Add | Decrement -> Subtract in
      let before, after = field_combined ctx ~receiver ~key operator (Number (1.0, Lexer.Integer, position)) ~position ~is_wanted in
      let field = field_kind (Option.get (Node_kinds.natural facts receiver)) key in
      local_get ctx (match fixity with Postfix -> before | Prefix -> after);
      Some field
  | Assign { target = To_member (receiver, key); operator = Combine operator; value = right; position; _ } ->
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Compound _, _) -> true | _ -> false in
      let _, after = field_combined ~site:e ctx ~receiver ~key operator right ~position ~is_wanted in
      local_get ctx after;
      Some (field_kind (Option.get (Node_kinds.natural facts receiver)) key)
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
  | Index { receiver; _ } when (match Node_kinds.natural facts receiver with Some (Array _ as k) -> is_inline ctx k | _ -> false) ->
      invalid_arg "Lower: an inline array's item read as one value"
  | Assign { target = To_index { receiver; _ }; operator = Set; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _ as k) -> is_inline ctx k | _ -> false) ->
      invalid_arg "Lower: a store into an inline array used as a value"
  (* A read Loop_spans proved inside its array, in a fast copy: no check,
     the items address the local read before the loop. *)
  | Index { receiver; key; _ } when is_proved_read ctx e ->
      let kind = array_kind facts receiver in
      let layout = item_layout kind in
      known ctx ~kind:Value_kind.Integer key;
      let i = new_local ctx Value_kind.Integer in
      local_set ctx i;
      item_address ~items:(Program_facts.Node_table.find ctx.proved_items e) ctx ~array:i ~index:(Index_i64 i) layout;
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
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value = stored; position; _ } ->
      item_stored ctx ~store:e ~receiver ~key ~stored ~position;
      Some (item_kind (array_kind facts receiver))
  | Call { callee = Member { receiver; key = "join"; _ }; arguments = [ Single separator ]; _ } ->
      known ctx ~kind:(array_kind facts receiver) receiver;
      known ctx ~kind:Value_kind.Text separator;
      array_call ctx Runtime.join_routine;
      Some Value_kind.Text
  (* A push onto an inline array: the item's slots, then one more item. *)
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
  (* An array's slice, unshift and a boolean[]'s lastIndexOf (Array_methods),
     each by the receiver's layout (Item_layout). *)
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
  | Call { callee = Member { receiver; key = "lastIndexOf"; _ }; arguments = [ Single sought ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Array _) -> true | _ -> false) ->
      known ctx ~kind:(array_kind facts receiver) receiver;
      known ctx ~kind:Value_kind.Boolean sought;
      array_method_call ctx Array_methods.byte_last_index_routine;
      Some Value_kind.Integer
  (* A cut between a surrogate pair's halves stops the run with the
     runtime's cut text (slice's own stop, Memory_layout.cut_text): one
     rule with the VM's, which refuses the same cut (vm/value_rules.ml,
     units_sliced and lone_surrogate_why); kava refuses a lone surrogate
     written in a literal. *)
  | Call { callee = Member { receiver; key = "slice"; _ }; arguments; _ } ->
      known ctx ~kind:Value_kind.Text receiver;
      (match arguments with
       | [ Single start; Single stop ] -> known ctx ~kind:Value_kind.Number start; known ctx ~kind:Value_kind.Number stop
       | _ -> invalid_arg "Lower: a slice Lower_refusals refuses");
      runtime_call ctx Runtime.slice_routine;
      Some Value_kind.Text
  (* A string method of String_methods: the receiver, the arguments, then
     the stop's text (the VM's, with the call's line) where it has one. *)
  | Call { callee = Member { receiver; key; _ }; arguments; position; _ }
    when Option.is_some (String_methods.routine_of_key key) && Node_kinds.natural facts receiver = Some Value_kind.Text ->
      known ctx ~kind:Value_kind.Text receiver;
      let text_handed text =
        i32_const ctx (constant_address ctx.shared text);
        i32_const ctx (String.length text)
      in
      (* Each argument at its kind (String_methods.arguments_of_key). *)
      let kinds = Option.value ~default:[] (String_methods.arguments_of_key key) in
      if List.length kinds <> List.length arguments then invalid_arg "Lower: a string method Lower_refusals refuses";
      List.iter2
        (fun argument (kind : String_methods.argument) ->
          match argument with
          | Single a -> known ctx ~kind:(match kind with Text_argument -> Value_kind.Text | Number_argument -> Value_kind.Number) a
          | Spread _ -> invalid_arg "Lower: a spread argument Lower_refusals refuses")
        arguments kinds;
      if key = "toUpperCase" || key = "toLowerCase" then i32_const ctx (if key = "toUpperCase" then 1 else 0);
      Option.iter text_handed (String_methods.stop_text key ~line:position.line);
      if String_methods.is_bounded key then text_handed (String_methods.too_long_text ~line:position.line);
      method_call ctx (Option.get (String_methods.routine_of_key key));
      Some (if key = "split" then Value_kind.Array Kava_types.Text else Value_kind.Text)
  | Call { callee = Member { receiver; key = "charCodeAt"; _ }; arguments = [ Single index ]; _ } ->
      known ctx ~kind:Value_kind.Text receiver;
      known ctx ~kind:Value_kind.Number index;
      read_call ctx String_reads.char_code_at_routine;
      Some Value_kind.Number
  | Call { callee = Member { receiver; key = ("indexOf" | "includes") as key; _ }; arguments = [ Single sought ]; _ } ->
      known ctx ~kind:Value_kind.Text receiver;
      known ctx ~kind:Value_kind.Text sought;
      add ctx (Wasm_instr.F64_const 0.0);
      read_call ctx String_reads.index_of_routine;
      if key = "includes" then (add ctx (Wasm_instr.I64_const 0L); numeric ctx Numeric_op.I64_ge_s; Some Value_kind.Boolean)
      else Some Value_kind.Integer
  | Call { callee = Name ("indexOfFrom", (Global _ | Undeclared), _); arguments = [ Single s; Single sought; Single from ]; _ } ->
      known ctx ~kind:Value_kind.Text s;
      known ctx ~kind:Value_kind.Text sought;
      known ctx ~kind:Value_kind.Number from;
      read_call ctx String_reads.index_of_routine;
      Some Value_kind.Integer
  (* A loop index's remainder kept as a counter (Wrapped_remainders): the
     zero test as the `%` writes it, then the counter. *)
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
      (* A number's operand may be an i32, which kava widens exactly. *)
      known ctx ~kind left;
      known ctx ~kind right;
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap ((Overflow | Remainder), _) -> true | _ -> false in
      binary_applied ~divisor:(Some right) ctx kind operator ~position ~is_wanted;
      Some kind
  (* If_conversion plans the form: both sides and i32.and or i32.or (booleans
     are 0 or 1, Value_kind), or the branch. *)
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
  (* If_conversion plans the form: the test's own 0 or 1, a select of
     both arms, or the branch. *)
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
      (* An Owned string conditional (String_counts) shares inside its
         borrowed arm: a branch, so only the arm taken counts. *)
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
           (* The arms lowered and judged first, then written again in their
              form: the test's local is made only for a select. *)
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
  (* Math's methods at the kind typing proved their answer (the call's
     site): an integer's when every argument is one and the method keeps
     integers (min, max, abs, floor, ceil, round, trunc; imul an i32's),
     else a number's, each integer argument widened. On integers: min and
     max by compare and select; abs by negating a negative, an i32's
     checked by its Absolute trap (|-2^31| leaves i32's range); the
     roundings are the integer itself; imul the low words' i32 product. *)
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
               (* x when x >= 0, else 0 - x: select takes its first when the test holds. *)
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
  (* kava's conversions, their traps at the name. toNumber keeps its value
     (exact: kava's integers are inside ±(2^53 - 1)); so do toI32 and toI64
     of an integer that fits, the same i64. A narrowing one (Converted) is
     checked on its value as a double, exact for an integer too. *)
  | Call { callee = Name ("toNumber", (Global _ | Undeclared), at); arguments = [ Single a ]; _ } ->
      kept_recorded ctx at;
      known ctx ~kind:Value_kind.Number a;
      Some Value_kind.Number
  | Call { callee = Name (("toI32" | "toI64"), (Global _ | Undeclared), at); arguments = [ Single a ]; _ } -> (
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
  (* wrapI32(x): ToInt32 of x, an i32. An integer's low word; a number's
     (or a bare literal's) cut toward 0, then taken modulo 2^32 by
     t - floor(t / 2^32) * 2^32, exact (each step's true answer is a
     double, so each is computed exactly), in [0, 2^32): its low word.
     NaN and the infinities make it NaN, which the saturating conversion
     takes to 0, as ToInt32 does. Its trap never fires (Lower_traps'
     wrapped). *)
  | Call { callee = Name ("wrapI32", (Global _ | Undeclared), at); arguments = [ Single a ]; _ } ->
      (match trap_found ctx at ~is_wanted:(function Trap.Integer_trap (Wrapped, _) -> true | _ -> false) with
       | Some trap -> Lower_traps.wrapped ctx.shared.census trap
       | None -> failwith "kava bug: a wrapI32 with no trap proved");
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
  (* divTrunc and divFloor: both operands of the answer's integer kind,
     in order, then the check of the trap kava proved at the name. *)
  | Call { callee = Name ((("divTrunc" | "divFloor") as name), (Global _ | Undeclared), at); arguments = [ Single a; Single b ]; _ } -> (
      known ctx ~kind:Value_kind.Integer a;
      known ctx ~kind:Value_kind.Integer b;
      let is_wanted (operation : Trap.operation) : bool =
        match operation, name with
        | Trap.Integer_trap (Divided, _), "divTrunc" | Trap.Integer_trap (Floored, _), "divFloor" -> true
        | _ -> false
      in
      match trap_found ctx at ~is_wanted with
      | Some trap -> Lower_traps.divided_recorded (emitter ctx) ctx.shared.census trap ~constant_divisor:(is_carried_constant ctx b); Some Value_kind.Integer
      | None -> failwith "kava bug: a division with no trap proved")
  | Call { callee = Name (_, slot, _); arguments; _ } -> (
      let binding = slot_binding slot in
      if Value_records.is_flat_result ctx.shared.values binding then invalid_arg "Lower: a call answering slots read as one value";
      match Inlining.plan ctx.shared.inlining ~context:ctx.inline_context ~in_start:ctx.is_start ~is_constant:(fun b -> B.mem ctx.constants b) ~call:e binding arguments with
      | Some plan -> inlined_call ctx plan arguments ~into:None
      | None ->
      arguments_pushed ctx binding arguments;
      add ctx (Wasm_instr.Call (Func_index.of_int (function_index ctx.shared binding)));
      Program_facts.result_kind facts binding)
  | _ -> invalid_arg "Lower: an expression Lower_refusals refuses"

(* A call's arguments, in order, each at its parameter's kind; a flat
   parameter's (Value_records) as its slots' values. *)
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

(* [e], of a value record's [kind], as slots (Value_records): a flat form
   lowered as its slots; an object (an item read, a field of an object, a
   top-level binding) unboxed. *)
and slots ctx ~kind (e : expression) : slots =
  if Value_records.is_flat_form ctx.shared.values e then flat_lowered ctx ~kind e
  else begin
    known ctx ~kind e;
    unboxed ctx kind
  end

(* A flat form's slots: a literal's values in written order, each field's
   at its entry (a key written twice takes its last value); a flat
   binding's own locals; a call's answers; a field's slots among its
   receiver's; a conditional's arm's, into new locals. *)
and flat_lowered ctx ~kind (e : expression) : slots =
  match e with
  | Object_lit parts ->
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
      match Inlining.plan ctx.shared.inlining ~context:ctx.inline_context ~in_start:ctx.is_start ~is_constant:(fun b -> B.mem ctx.constants b) ~call:e binding arguments with
      | Some plan -> ignore (inlined_call ctx plan arguments ~into:(Some into)); into
      | None ->
          arguments_pushed ctx binding arguments;
          add ctx (Wasm_instr.Call (Func_index.of_int (function_index ctx.shared binding)));
          List.iter (fun (l, _) -> local_set ctx l) (List.rev into);
          into)
  (* A field of an inline item: that field's slots alone, loaded. *)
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

(* An inline item's place (is_inline_chain): the i32 local holding its
   item's address, the first slot of the field the chain reads, and that
   field's kind. An item read checks its index (a read Loop_spans proved
   has no check); nothing is loaded. *)
and inline_field ctx (e : expression) : int * int * Value_kind.t =
  match e with
  | Index { receiver; key; position; _ } ->
      let array = array_kind ctx.shared.facts receiver in
      let item, shift = match inline_items ctx array with Some x -> x | None -> invalid_arg "Lower: an item of no inline array" in
      let at = new_typed_local ctx Value_type.I32 in
      (match Program_facts.Node_table.find_opt ctx.proved_items e with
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

(* Math.round of the f64 on the stack, as JavaScript rounds: halves toward
   +Infinity. No wasm instruction rounds so (f64.nearest takes halves to
   even), so: x - floor(x) >= 0.5 ? ceil(x) : floor(x), equivalent to
   the VM's rule (vm/builtin_rules.ml, Round: floor(x) + 1 when x -
   floor(x) >= 0.5, with a branch that keeps -0 for x in [-0.5, 0)). The
   difference is exact for every finite x: for x >= 1 or x <= -1,
   floor(x) is within a factor of 2 of x (Sterbenz); for x in [-1, -0.5]
   so is -1; in [0, 1) floor(x) is 0; in (-0.5, 0) the true difference is
   past 0.5, and rounding is monotonic, so the computed one is at least
   0.5 too. ceil keeps the sign, so
   [-0.5, -0] gives -0; NaN and the infinities make the difference NaN,
   the test false, and floor keeps them. *)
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

(* [e] walked for what it does, its value dropped: a bare number literal
   as a number. *)
and walked_dropped ctx e =
  match value ctx e with Some _ -> add ctx Wasm_instr.Drop | None -> ()

(* Lowers [e] as a value of [kind], the one home of how a value meets
   its place: of its own kind, or an integer where kava's types take it as
   a number, widened exactly (kava's integers are inside ±(2^53 - 1), and
   kava admits only an i32 there, never an i64). Every place a value goes
   comes through here: an operand, an argument, a declaration, an
   assignment, a returned value, an item and a field. Any other kind is
   kava's bug. *)
and known ctx ~kind e =
  match e, kind with
  (* A Map, a Set or an object made for its place: typing keeps no type at
     a `new` or an object literal (Map_forms), so the place's kind is
     what it is made as. *)
  | New _, (Map _ | Set _) when Map_forms.is_made e ->
      maps_call ctx Maps_runtime.new_routine;
      (* Its texts word (Maps_runtime): which of its words are counted
         strings, for its release. *)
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
  | Object_lit parts, Object _ when not (Value_records.is_flat_literal ctx.shared.values e) -> object_made ctx kind parts; site_kept ctx e
  (* An integer literal in a number's place: its widening folded, the
     double itself (exact: kava's integers are inside ±(2^53 - 1)). *)
  | (Number (f, _, _) | Unary { operator = Negate; operand = Number (f, _, _); _ }), Value_kind.Number
    when Node_kinds.natural ctx.shared.facts e = Some Value_kind.Integer ->
      add ctx (Wasm_instr.F64_const f);
      (match e with Number _ -> () | _ -> numeric ctx Numeric_op.F64_neg)
  (* An unjudged program's literal (typing keeps no types there, so it is
     JavaScript's number) in an integer's place (`~1`, `7 | 0`): its
     ToInt32, an exact conversion for a whole literal, folded. *)
  | Number (f, _, _), Value_kind.Integer when (not ctx.shared.facts.is_judged) && Float.is_integer f && Float.abs f <= 2147483648.0 ->
      add ctx (Wasm_instr.I64_const (Int64.of_float f))
  | Unary { operator = Negate; operand = Number (f, _, _); _ }, Value_kind.Integer
    when (not ctx.shared.facts.is_judged) && Float.is_integer f && Float.abs f <= 2147483648.0 ->
      add ctx (Wasm_instr.I64_const 0L);
      add ctx (Wasm_instr.I64_const (Int64.of_float f));
      numeric ctx Numeric_op.I64_sub
  | _ ->
  match value ctx e, kind with
  | Some k, _ when Value_kind.equal k kind -> ()
  | Some Value_kind.Integer, Value_kind.Number -> numeric ctx Numeric_op.F64_convert_i64_s
  | _ -> failwith "kava bug: an operand's kind is not its operation's"

(* What Lower_maps needs of this function. *)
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

(* `l && a[k]`'s right side, If_conversion's Guarded_read, with l's i32 on
   the stack: l kept in a local as the guard, a and k into locals, the read
   under the guard (Lower_traps.item_read_guarded: its check fires exactly
   when the branch form's would, its address 0 when l is false), the span
   checked, and the value masked by l. *)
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

(* An array literal of [kind]: a new array of its count of items (the
   runtime's new, which sets the length), then each item's value, in
   order, stored at its place in the record's first room, which holds the
   count: nothing moves the items while they are written. Left on the
   stack. *)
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

(* An array literal with a spread: a new empty array of its layout, then
   each item in written order, a single one pushed and a spread's items
   appended (Array_methods' extended). Left on the stack. *)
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

(* One side of a comparison at [kind]: the written tag of a tag comparison
   ([compared], Node_kinds.tag_compared) is its variant's number. *)
and compared_side ctx ~kind ~compared (side : expression) =
  match (side, compared) with
  | Text _, Some (union, tag) -> add ctx (Wasm_instr.I64_const (Int64.of_int (Union_facts.tag_number union tag)))
  | _ -> known ctx ~kind side

(* An object literal of [kind]: its values evaluated in written order
   (the design's 3.9), each into a local; then the runtime's new object
   with room for the field set's entries (object_built), its count of keys, and each entry's key and value at its
   field's place (Record_layout): a key written twice keeps its place and
   takes its last value. Left on the stack. *)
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

(* `o.k op= v` or a step of `o.k`: the object, then the field read, then
   the right side (the design's 3.9), the operation (an integer's checked
   by the trap kava proved at [position] that [is_wanted] picks; a
   string's `+=` joined), then the store. Leaves nothing; answers the
   locals holding the value before and after. *)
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
  (* String_counts' target read: the old string takes a unit while the
     right side runs, when that may give the field a new one. *)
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
  (* A counted string field (`o.k += x`): the joined string takes the field
     as its holder, or one more when its site's slot holds it too; the old
     one dropped after the store. *)
  let is_counted : bool = field = Value_kind.Text && String_counts.counting (counts ctx) in
  if is_counted && (match site with Some e -> site_holds ctx e | None -> false) then begin
    local_get ctx after;
    text_shared ctx;
    add ctx Wasm_instr.Drop
  end;
  (* Held, the right side may have given the field a new value: the one
     the store overwrites is dropped, then the old one's unit. *)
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
  (before, after)

(* An item's value, as its array's layout holds it: an i32[]'s integer as
   its double. *)
and item_value ctx kind v =
  known ctx ~kind:(item_kind kind) v;
  if item_layout kind = Item_layout.Integer_doubles then numeric ctx Numeric_op.F64_convert_i64_s

(* `a[i] = v` as a value: the array, the index and the value walked in
   order (the design's 3.9), then the store's check, after the value (which
   may push), then the store (Item_stores), which overwrites inside the
   array and appends at its length; in a fast copy, a store Loop_spans
   proved has neither check nor append. Leaves the value stored. *)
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
  let proved = Program_facts.Node_table.find_opt ctx.proved_items store in
  if proved = None then item_trap_checked ctx position Trap.Stored ~array:a ~index:i;
  (* A held array's item given a new value: its old one dropped (a store at
     the length appends, dropping nothing). *)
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
  (* A counted string item: the old one (none at the length, where the
     store appends) dropped after the store. *)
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
      push = (fun () -> array_call ctx (Item_layout.push_routine layout)) }
  in
  Item_stores.stored writer layout ~proved:(proved <> None) ~array:a ~index:i ~value:x;
  Option.iter (fun old -> local_get ctx old; text_dropped ctx) old;
  local_get ctx x

(* An array literal of an inline array: a new array of its count of items
   (I64Words' code: raw), then each item's slots stored at its place, in
   order. Left on the stack. *)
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

(* `a[i] = v` into an inline array, a whole statement: the array, the
   index and the value's slots in order, then the store's check; at the
   length the array grows by one (Arrays' reserve), then the slots are
   written at the item, in place. A store Loop_spans proved has neither
   check nor growth. *)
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
  (match Program_facts.Node_table.find_opt ctx.proved_items store with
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

(* The check of the item trap kava proved at [position]; one it didn't is
   its bug. *)
and item_trap_checked ctx position operation ~array ~index =
  let is_wanted (op : Trap.operation) : bool = op = Trap.Item_trap operation in
  match trap_found ctx position ~is_wanted with
  | Some trap -> Lower_traps.item_checked (emitter ctx) ctx.shared.census trap ~array ~index
  | None -> failwith "kava bug: an item's read or store with no trap proved"


(* A test's truth as an i32. *)
and tested ctx e =
  let kind = number_or (value ctx e) in
  truth ctx kind

(* [e] as a piece of a string (a bare number literal is a number). *)
and piece ctx e = piece_made ctx (number_or (value ctx e))

(* A template: its first text, then each substitution joined with the text
   after it, in order. *)
and templated ctx parts expressions =
  match parts with
  | [] -> invalid_arg "Lower: a template with no text"
  | first :: rest ->
      string_constant ctx first;
      let acc = new_local ctx Value_kind.Text in
      local_set ctx acc;
      (* Each join's string past the first is the next one's operand only:
         dropped once joined, in a module that counts. *)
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

(* A call Inlining planned as a copy (Inlining's header): the arguments in
   source order, each Fresh one at its parameter's kind as a call passes
   it, set into a new local, last first; an Aliased one's parameter reads
   the caller's local itself (Inlining.plan decided it is one, of the
   parameter's kind); a Constant one's parameter is its literal at each
   read (the Name arm, ctx.constants), with no local. Then the callee's body, its
   `return`s going to the copy's end (return_to): in a block with the
   result's type for Block, ended by Unreachable where a result is owed
   (as finished ends a function); or straight through for Falls_through.
   Around the body, the caller's loops are hidden (a copy's break can't
   reach them) and the census copies (Trap_census.copy_entered). *)
and inlined_call ctx (plan : Inlining.plan) arguments ~(into : slots option) =
  let f = plan.copy.callee in
  let d = f.definition in
  let kinds = Array.of_list (Program_facts.parameter_kinds f) in
  let result = match f.signature with Some { result = Some shape; _ } -> Value_kind.of_shape shape | _ -> None in
  let parameter_kind i = if i < Array.length kinds then kinds.(i) else None in
  let bound =
    Long_lists.mapi
      (fun i ((argument : element), (planned : Inlining.argument)) ->
        let parameter = Binding.nth d.base i in
        match parameter_kind i, argument with
        (* A flat parameter (Value_records): the caller's slots themselves
           when Aliased, else a copy of the argument's in new locals. *)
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
  (* Bound only now, every argument evaluated: an argument's own copy of
     this function (`g(a, g(a, b))`) binds the same parameters again. *)
  List.iter
    (fun (parameter, kind, bound_to) ->
      match bound_to with
      | `Flat s -> B.remove ctx.constants parameter; B.replace ctx.flat parameter s
      | `Constant literal -> B.replace ctx.constants parameter (literal, kind)
      | `Local index -> B.remove ctx.constants parameter; B.replace ctx.locals parameter (index, kind)
      | `Fresh ->
          B.remove ctx.constants parameter;
          let l = new_local ctx kind in
          local_set ctx l;
          B.replace ctx.locals parameter (l, kind))
    (List.rev bound);
  (* The copy's own scope (its Holding strings), and its statements'
     temporaries apart from the caller's statement's (an argument's
     temporary lives to the caller's statement's end). A Holding parameter
     takes its unit at the copy's entry. *)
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
  (* The caller's loops and walks are hidden from the copy: a break, a
     continue or a return inside it leaves none of them, so releases none
     of their walks (the focused review's finding). *)
  let loops = ctx.loops and walks = ctx.walks and return_to = ctx.return_to and inline_context = ctx.inline_context in
  ctx.loops <- [];
  ctx.walks <- [];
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
  ctx.walks <- walks;
  ctx.return_to <- return_to;
  ctx.inline_context <- inline_context;
  if into <> None then None else result

(* The routine that prints a value of [kind], its offset from the block's
   first. *)
let print_routine (kind : Value_kind.t) ~is_last =
  match kind, is_last with
  | (Array _ | Object _ | Map _ | Set _), _ -> invalid_arg "Lower: an array or an object printed"
  | (Number | Integer), true -> own_routine Runtime.print_number_routine
  | (Number | Integer), false -> own_routine Runtime.write_number_routine
  | Boolean, true -> own_routine Runtime.print_boolean_routine
  | Boolean, false -> own_routine Runtime.write_boolean_routine
  | Text, true -> Runtime.print_routine
  | Text, false -> Runtime.write_routine

(* console.log: every argument evaluated first, in order, each into a
   local (a call among them may print), then each written: a value then a
   space, the last a newline. A literal text is one constant with its
   separator. An i64 prints through f64: kava's i64 range is ±(2^53 - 1)
   (middle/kava_integers.mli, safe_integer_range), every value of which a
   double holds exactly. *)
type printed_value = Printed_text of string | Printed_local of int * Value_kind.t

let printed ctx arguments =
  let count = List.length arguments in
  let text_written text =
    i32_const ctx (constant_address ctx.shared text);
    i32_const ctx (String.length text);
    runtime_call ctx (own_routine Runtime.write_all_routine)
  in
  if count = 0 then text_written "\n";
  let evaluated =
    Long_lists.map
      (fun argument ->
        match argument with
        | Single (Text s) -> Printed_text s
        | Single e ->
            let kind =
              match number_or (value ctx e) with
              | Integer -> numeric ctx Numeric_op.F64_convert_i64_s; Value_kind.Number
              | kind -> kind
            in
            let local = new_local ctx kind in
            add ctx (Wasm_instr.Local_set (Local_index.of_int local));
            Printed_local (local, kind)
        | Spread _ -> invalid_arg "Lower: a spread")
      arguments
  in
  List.iteri
    (fun i printed_value ->
      let is_last : bool = i = count - 1 in
      match printed_value with
      | Printed_text s -> text_written (s ^ if is_last then "\n" else " ")
      | Printed_local (local, kind) ->
          add ctx (Wasm_instr.Local_get (Local_index.of_int local));
          runtime_call ctx (print_routine kind ~is_last))
    evaluated

(* `const b = v` or `b = v`, a whole statement, b a replaced literal's
   binding: the literal sets its site's fields, each value in written order
   (none reads the literal's own group: Scalar_sites holds it); a copy from
   another of its bindings is nothing. *)
let scalar_bound ctx binding (v : expression) =
  match v, scalar_site ctx binding with
  | Object_lit parts, Some n ->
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

(* The binding of a name's slot when it is a replaced literal's. *)
let scalar_slot ctx (slot : slot) =
  match slot with Local { binding; _ } when scalar_site ctx binding <> None -> Some binding | _ -> None

let combined ?(counted = false) ?(old_held = false) ctx place operator value_expression ~site ~position ~is_wanted =
  let kind = place_kind place in
  if kind = Value_kind.Text then begin
    (* `s += e`: s read first, then e, joined. A counted place takes the
       joined string as its holder (one more when its site's slot holds it
       too) and drops its old one. *)
    place_read ctx place;
    (* The old value takes a unit while the right side runs when
       String_counts' plan says so (a global a call there may give a new
       value), the unit dropped once joined. *)
    let is_global : bool = counted && old_held in
    if is_global then text_shared ctx;
    let a = piece_made ctx Value_kind.Text in
    let b = piece ctx value_expression in
    pieces_joined ctx a b ~after:"";
    if is_global then begin local_get_piece ctx a; text_dropped ctx end;
    Option.iter (site_kept ctx) site;
    if counted then begin
      if (match site with Some e -> site_holds ctx e | None -> false) then text_shared ctx;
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

(* The one shape an in-place append takes: the whole statement `s = s + x`
   or `s += x`, s a string binding and x a string. Its site's value is s's
   new value, and nothing in the statement reads s's old one after x is
   made, so append (Frees_runtime) may write s's block or free the site's
   previous one before the statement's end. The site and x, or None. *)
let appended_shape facts (e : expression) =
  let is_text binding right : bool =
    Program_facts.binding_kind facts binding = Some Value_kind.Text && Node_kinds.natural facts right = Some Value_kind.Text
  in
  match e with
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set;
             value = Binary { operator = Add; left = Name (_, Local { binding = read; _ }, _); right; _ } as site; _ }
    when Binding.compare read binding = 0 && is_text binding right -> Some (site, right)
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine Add; value = right; _ } when is_text binding right -> Some (e, right)
  | _ -> None

(* The in-place append's site in [e], a statement's expression, when the
   statement may free the site's previous value. *)
let appended_site ctx (e : expression) =
  match ctx.shared.frees with
  | None -> None
  | Some frees -> (
      match appended_shape ctx.shared.facts e with
      (* A counted name's append is String_counts' to plan (append_plan). *)
      | Some _ when String_counts.append_plan (counts ctx) e <> None -> None
      | Some (site, right) -> (
          let n = Escapes.site_index frees.escapes site in
          copy_answered ctx "Escapes.site_index" (n <> None);
          match n with
          | Some n when List.mem n ctx.freeable_now -> Some (n, right)
          | _ -> None)
      | None -> None)

(* Release point 2: an owner given a new value (`a = v`): v first (the
   design's 3.9 order), then the old value released, then v stored. The old
   value is kept when a loop walks it (its release waits for the loop:
   walk_released), compared at run time against each walk of the owner
   around; and when a loop walks a part of it, it is left (a leak, never a
   free under the loop). A rule-8 give-back (`xs = xs.filter(...)`, a
   copy of xs's own items) releases the old array's record and items block
   only: the new one holds its items (the review's finding 1). *)
let owner_given ctx binding right =
  let place = place_of_binding ctx binding in
  let kind = place_kind place in
  known ctx ~kind right;
  let fresh = new_local ctx kind in
  local_set ctx fresh;
  let walks = List.filter (fun (w : walk) -> Binding.compare w.walked binding = 0) ctx.walks in
  let is_part_walked : bool = List.exists (fun (w : walk) -> w.walked_local = None) walks in
  let is_given_back : bool =
    match right with
    | Call { callee = Member { receiver = Name (_, Local { binding = b; _ }, _); key = "filter" | "slice" | "toSorted" | "toReversed"; _ }; _ } ->
        Binding.compare b binding = 0
    | _ -> false
  in
  (if not is_part_walked then
     match owned_plan ~family:(if is_given_back then Shallow else Deep) ctx kind with
     | None -> ()
     | Some plan ->
         let old = new_local ctx kind in
         place_read ctx place;
         local_set ctx old;
         (* Each walk of the old value takes its release (its flag set). *)
         List.iter
           (fun (w : walk) ->
             match w.walked_local, w.deferred with
             | Some l, Some flag ->
                 local_get ctx old; local_get ctx l; numeric ctx Numeric_op.I64_eq;
                 let walked = Code.if_ ctx.code Block_type.Empty in
                 i32_const ctx 1; local_set ctx flag;
                 Code.end_ ctx.code walked
             | _ -> ())
           walks;
         i32_const ctx 1;
         List.iter
           (fun (w : walk) ->
             match w.walked_local with
             | Some l -> local_get ctx old; local_get ctx l; numeric ctx Numeric_op.I64_ne; numeric ctx Numeric_op.I32_and
             | None -> ())
           walks;
         let label = Code.if_ ctx.code Block_type.Empty in
         local_get ctx old;
         plan_released ctx plan;
         Code.end_ ctx.code label);
  local_get ctx fresh;
  place_written ctx place

(* `s += x` or `s = s + x` String_counts planned in place (its one
   decision, append_plan): append(s, x, s), the place's own value its site;
   append writes the block in place when it is on the heap and its count
   says the place is its one holder, and else copies and drops the old. *)
let counted_append ctx (e : expression) =
  match String_counts.append_plan (counts ctx) e, appended_shape ctx.shared.facts e, e with
  | Some { in_place = true; _ }, Some (_, right), Assign { target = To_name (_, slot, _); _ } -> Some (place_of_binding ctx (slot_binding slot), right)
  | _ -> None

let statement_expression ctx (e : expression) =
  match counted_append ctx e with
  | Some (place, right) ->
      place_read ctx place;
      known ctx ~kind:Value_kind.Text right;
      place_read ctx place;
      frees_call ctx Frees_runtime.append_routine;
      place_written ctx place
  | None ->
  match appended_site ctx e, e with
  | Some (n, right), Assign { target = To_name (_, slot, _); _ } ->
      (* s, then x, then append with the site's previous value, which it
         frees when it doesn't write s's block in place. *)
      let place = place_of_binding ctx (slot_binding slot) in
      let site_slot = site_local ctx.slots ctx n in
      place_read ctx place;
      known ctx ~kind:Value_kind.Text right;
      local_get ctx site_slot;
      frees_call ctx Frees_runtime.append_routine;
      add ctx (Wasm_instr.Local_tee (Local_index.of_int site_slot));
      place_written ctx place
  | _ ->
  match e with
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
          let old_held = String_counts.is_target_read_held (counts ctx) e in
          combined ~counted:(is_counted_place ctx (slot_binding slot) place) ~old_held ctx place op right ~site:(Some e) ~position ~is_wanted
      | Logically _ -> invalid_arg "Lower: a logical assignment")
  | Update { target = To_name (_, slot, _); step; position; _ } ->
      let place = place_of_binding ctx (slot_binding slot) in
      combined ctx place (match step with Increment -> Add | Decrement -> Subtract) (Number (1.0, Lexer.Integer, position))
        ~site:None ~position ~is_wanted:is_stepped_trap
  | Call { callee = Member { receiver = Name ("console", Global _, _); key = "log"; _ }; arguments; _ } ->
      printed ctx arguments
  (* A store into an inline array (Value_records' rule 6), a whole statement. *)
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value = stored; position; _ }
    when (match Node_kinds.natural ctx.shared.facts receiver with Some (Array _ as k) -> is_inline ctx k | _ -> false) ->
      inline_stored ctx ~store:e ~receiver ~key ~stored ~position
  (* A call answering a value record's slots, its answer dropped: the slots
     set and never read (Value_records places it a whole statement). *)
  | Call { callee = Name (_, Local { binding; _ }, _); _ } when Value_records.is_flat_result ctx.shared.values binding ->
      ignore (flat_lowered ctx ~kind:(Option.get (Program_facts.result_kind ctx.shared.facts binding)) e)
  (* A sort statement, its comparator lifted (Comparators): the array, then
     the comparator's sort routine, which sorts it in place. *)
  | Call { callee = Member { receiver; key = "sort"; _ }; arguments = [ Single (Name (_, Local { binding; _ }, _)) ]; _ }
    when Program_facts.is_comparator ctx.shared.facts binding ->
      known ctx ~kind:(array_kind ctx.shared.facts receiver) receiver;
      add ctx (Wasm_instr.Call (Func_index.of_int (sort_index ctx.shared binding)))
  | _ -> (
      match value ctx e with
      | Some _ -> add ctx Wasm_instr.Drop
      | None -> ())

(* An expression or declaration statement lowered by [lower] with O2's
   frees: each site Liveness.freeable_after lets free its previous value
   moves that value aside when it runs (site_kept), and the statement's end
   releases it. freeable_after is the one question asked: right after a
   site, its previous value may still sit in an array being built or on the
   stack, and only the statement's end has none. *)
let with_frees ctx (s : statement) lower =
  (* The statement's end: its temporaries dropped (String_counts). *)
  let lower () = lower (); temporaries_dropped ctx in
  match ctx.shared.frees with
  | None -> lower ()
  | Some frees ->
      let freeable = Liveness.freeable_after frees.liveness s in
      copy_answered ctx "Liveness.freeable_after" (freeable <> []);
      let freed =
        List.filter_map
          (fun (e, is_freeable) ->
            if not is_freeable then None
            else
              match Escapes.site_index frees.escapes e, Escapes.site_at frees.escapes e with
              | Some n, Some site
                when not (Pass_reset.is_in_proved_loop frees.passes n || Scalar_sites.is_replaced_site frees.scalars n || Owned_frees.is_owner_held frees.owned n
                          || String_counts.is_taken frees.counts n) ->
                  Some (n, site.form)
              | _ -> None)
          freeable
      in
      if freed = [] then lower ()
      else begin
        ctx.freeable_now <- Long_lists.map fst freed;
        let appended = match s with Expression e -> Option.map fst (appended_site ctx e) | _ -> None in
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

(* A proved loop's mark (Pass_reset): taken at its head, before its exit
   block, into a local; None for a loop not proved. *)
let pass_marked ctx (loop : statement) =
  match ctx.shared.frees with
  | Some frees when (let proved = Pass_reset.is_proved frees.passes loop in copy_answered ctx "Pass_reset.is_proved" proved; proved) ->
      frees_call ctx Frees_runtime.pass_mark_routine;
      let m = new_typed_local ctx Value_type.I64 in
      local_set ctx m;
      ctx.marks <- m :: ctx.marks;
      Some m
  | _ -> None

(* At each jump back: the pass's heap handed back, the mark answered again. *)
let pass_ended ctx = function
  | Some m -> local_get ctx m; frees_call ctx Frees_runtime.pass_end_routine; local_set ctx m
  | None -> ()

(* At the loop's exit block's end: the floor put back. *)
let pass_exited ctx = function
  | Some m -> local_get ctx m; frees_call ctx Frees_runtime.pass_exit_routine; ctx.marks <- List.tl ctx.marks
  | None -> ()

(* Before a `return` inside proved loops: the floor the outermost found put
   back (an inner one's floor is only its outer pass's). *)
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

(* A Map's keys, values or entries, a Set's items, walked in place by an
   entry's place from 0 (Lower_maps.walk_step), each name written before
   the body runs; never a proved loop (Pass_reset). *)
and collection_walk ctx ({ pattern; body; labels; _ } : for_of_loop) (walk : Map_forms.walk) collection =
      let kind = Option.get (Node_kinds.natural ctx.shared.facts collection) in
      let w = maps_writer ctx in
      (* The walk's own scope: its names' counted strings, if Holding. *)
      scope_entered ctx;
      known ctx ~kind collection;
      let r = new_local ctx kind and place = new_typed_local ctx Value_type.I32 and entry = new_typed_local ctx Value_type.I32 in
      local_set ctx r;
      temporaries_dropped ctx;
      i32_const ctx 0;
      local_set ctx place;
      let deferred = walk_flag_made ctx collection in
      let target (t : Map_forms.target) =
        let binding = slot_binding t.slot in
        let place = place_of_binding ctx binding in
        (place, is_counted_place ctx binding place)
      in
      (* A key or a value read into a Holding name: shared, the old dropped. *)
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
      let walked = walk_entered ?deferred ctx collection r in
      statement ctx body;
      ctx.loops <- List.tl ctx.loops;
      Code.end_ ctx.code continue_label;
      Code.br ctx.code top;
      Code.end_ ctx.code top;
      Code.end_ ctx.code exit_label;
      walk_left ctx walked;
      scope_left ctx

and plain_statement ctx (s : statement) =
  match s with
  | Expression e -> with_frees ctx s (fun () -> statement_expression ctx e; counters_stepped ctx e)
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
  (* `if (c) x++` with x an integer local (If_conversion's Test_added):
     c first, then x + c (x - c) with the step's own check, which can fire
     only when c is 1. *)
  | If (test, Expression (Update { target = To_name (_, slot, _); step; position; _ }), Empty)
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
  (* A value record's slots answered (Value_records): pushed for the
     function's results, or into an inlined copy's locals. *)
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
      (* The value made (a borrowed string shared by its Take), then its
         temporaries dropped and the releases: share, then drop. *)
      temporaries_dropped ctx;
      match ctx.return_to with
      | Function_end -> owners_released_at_return ctx; floor_restored ctx; slots_released ctx; add ctx Wasm_instr.Return
      | Copy_end { exit; _ } -> copy_scopes_released ctx exit; Option.iter (Code.br ctx.code) exit)
  | For_of { body; _ } when Unrolled_loops.plan ctx.shared.unrolled s <> None ->
      (* A for-of Unrolled_loops writes once per item: its body, its name
         read as each item's literal (ctx.constants, as an inlined copy's
         Constant parameter is), in order; copies 2..N inside the census's
         copy, held to copy 1's outcomes. The iterable is a bare name, so
         nothing is evaluated for it. *)
      let plan = Option.get (Unrolled_loops.plan ctx.shared.unrolled s) in
      let had = B.find_opt ctx.constants plan.name in
      ctx.unrolled_copies <- ctx.unrolled_copies + 1;
      List.iteri
        (fun k item ->
          if k > 0 then Trap_census.copy_entered ctx.shared.census;
          B.replace ctx.constants plan.name (item, Value_kind.Integer);
          statement ctx body;
          if k > 0 then Trap_census.copy_left ctx.shared.census)
        plan.items;
      ctx.unrolled_copies <- ctx.unrolled_copies - 1;
      (match had with Some c -> B.replace ctx.constants plan.name c | None -> B.remove ctx.constants plan.name)
  | For_of { pattern = Leaf (To_name (_, slot, _)); iterable; body; labels; _ }
    when (match Node_kinds.natural ctx.shared.facts iterable with Some (Array _) -> true | _ -> false) ->
      (* An array's items by a counted loop: an i32 place from 0, below the
         length read again each pass (a body that pushes is walked into its
         pushes, as node walks them), the item read and the place moved on
         before the body runs. *)
      let kind = array_kind ctx.shared.facts iterable in
      let layout = item_layout kind in
      (* The loop's own scope: its name's counted string, if Holding. *)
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
      let deferred = walk_flag_made ctx iterable in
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
           (* An inline array's item: its slots, into the name's. *)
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
           (* A flat name (Value_records) takes the item's fields. *)
           match target with
           | Some target when is_counted_place ctx binding target ->
               (* An item read into a Holding name: shared, the old dropped. *)
               text_shared ctx;
               counted_written ctx target;
               (match target with Local_place (l, _) -> text_held ctx l | Global_place _ -> ())
           | Some target -> place_written ctx target
           | None -> slots_copied ctx (unboxed ctx (item_kind kind)) (flat_slots ctx binding)));
      local_get ctx place; i32_const ctx 1; numeric ctx Numeric_op.I32_add; local_set ctx place;
      let continue_label = Code.block ctx.code Block_type.Empty in
      ctx.loops <- { exit_label; continue_label = Some continue_label; labels; scope_depth = List.length ctx.owner_scopes } :: ctx.loops;
      let walk = walk_entered ?deferred ctx iterable a in
      statement ctx body;
      ctx.loops <- List.tl ctx.loops;
      Code.end_ ctx.code continue_label;
      pass_ended ctx mark;
      Code.br ctx.code top;
      Code.end_ ctx.code top;
      Code.end_ ctx.code exit_label;
      walk_left ctx walk;
      pass_exited ctx mark;
      scope_left ctx
  | For_of { pattern = Leaf (To_name (_, slot, _)); iterable; body; labels; _ } ->
      (* A string's characters by code point (String_reads' character): a
         byte place from 0 to its count of bytes, moved past the
         character's own count of bytes before the body runs, so a body
         that writes the loop's name can't move it. *)
      (* The loop's own scope: its iterable when held (String_counts' Held)
         and its name's characters, each one dropped at the next. *)
      scope_entered ctx;
      known ctx ~kind:Value_kind.Text iterable;
      let s = new_local ctx Value_kind.Text and place = new_typed_local ctx Value_type.I32 in
      let character = new_local ctx Value_kind.Text in
      local_set ctx s;
      temporaries_dropped ctx;
      (* From 0 each time the loop is met: a loop inside a loop meets its
         place again. *)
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

(* The loop a `break l` or `continue l` names. *)
and labelled ctx label =
  match List.find_opt (fun l -> List.mem label l.labels) ctx.loops with
  | Some l -> l
  | None -> invalid_arg "Lower: a label of no loop"

(* A switch: its discriminant once, into a local; then a block for each
   case, nested so that ending case k's block starts case k's statements,
   which run on into case k + 1's (fall-through), all in an exit block a
   `break` leaves by. Inside the innermost, the dispatch: each case's test
   in written order, `===` to the discriminant, the first that holds
   branching to its case; none holding, to the default's case wherever it
   is written, or out. A test runs only until one holds, as in
   JavaScript. *)
and switched ctx discriminant cases =
  let facts = ctx.shared.facts in
  let kind = number_or (Node_kinds.arm_kind facts discriminant) in
  (* The switch's own scope: a held discriminant (String_counts' Held). *)
  scope_entered ctx;
  known ctx ~kind discriminant;
  let d = new_local ctx kind in
  local_set ctx d;
  temporaries_dropped ctx;
  let exit_label = Code.block ctx.code Block_type.Empty in
  let count = List.length cases in
  (* Blocks for cases count - 1 down to 0, case 0's innermost. *)
  let blocks = Array.make count exit_label in
  for k = count - 1 downto 0 do blocks.(k) <- Code.block ctx.code Block_type.Empty done;
  List.iteri
    (fun k (case : case) ->
      match case.test with
      | Some test -> (
          (* `===` at Node_kinds.compared's kind, as a comparison is. *)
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

(* A loop Loop_spans proves, placed twice: the span test (the index at
   least 0, the limit at most each array's length), then `if` the fast copy,
   each array's items address read once before it, its proved accesses with
   no check; `else` the loop as it was, which traps where it always did. The
   fast copy meets its traps as an inlined copy does (Lower_traps' copying
   mode), so each trap's one outcome is the checked copy's. Not inside a
   fast copy (it is innermost), nor for a loop Pass_reset marks. *)
and loop ctx s ~labels ~test_first ~body ~update ~test_after =
  let pass_proved = match ctx.shared.frees with Some frees -> Pass_reset.is_proved frees.passes s | None -> false in
  match if Program_facts.Node_table.length ctx.proved_items = 0 && not pass_proved then Loop_spans.of_loop ctx.shared.facts s else None with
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
        (fun ((access : expression), a) ->
          let local = snd (List.find (fun (b, _) -> Binding.compare a b = 0) items) in
          (* Defensive: it can't fire today. Loop_spans gives each access once,
             as the node it meets (a node has one receiver, so one array),
             and the table is empty when a plan is entered (a fast copy holds
             no plan inside it). Only a tree sharing one node at two places
             with two plans' arrays could reach it. *)
          match Program_facts.Node_table.find_opt ctx.proved_items access with
          | Some had when had <> local ->
              let offset = match access with Index { position; _ } | Assign { position; _ } -> position.offset | _ -> -1 in
              failwith (Printf.sprintf "kava bug: the proved access at byte %d is one node with two arrays" offset)
          | Some _ | None -> Program_facts.Node_table.replace ctx.proved_items access local)
        plan.accesses;
      Trap_census.copy_entered ctx.shared.census;
      loop_placed ctx s ~labels ~test_first ~body ~update ~test_after;
      Trap_census.copy_left ctx.shared.census;
      Program_facts.Node_table.reset ctx.proved_items;
      Code.else_ ctx.code label;
      loop_placed ctx s ~labels ~test_first ~body ~update ~test_after;
      Code.end_ ctx.code label

(* A loop: an exit block, a loop, the test before the body (it leaves when
   false), the body in a continue block, the update, the test after, then
   back to the top. *)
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
  Option.iter (fun u -> statement_expression ctx u; temporaries_dropped ctx; counters_stepped ctx u) update;
  pass_ended ctx mark;
  (match test_after with
   | Some test -> tested ctx test; temporaries_dropped ctx; Code.br_if ctx.code top
   | None -> Code.br ctx.code top);
  Code.end_ ctx.code top;
  Code.end_ ctx.code exit_label;
  pass_exited ctx mark;
  ctx.counters <- entered

(* A loop's counters (Wrapped_remainders) made at its entry, after a for
   loop's init: m = |n| and r = (m == 0 ? 0 : i % m), neither able to trap;
   pushed on ctx.counters. The counters as they were, to put back after
   the loop. *)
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

(* After a loop's step S, each of its counters stepped with the index:
   r + 1, or 0 where that is m. *)
and counters_stepped ctx e =
  List.iter
    (fun (c : counter) ->
      if c.step == e then begin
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

(* A function's lowered body: its parameters' kinds, its result's, its
   locals past the parameters, and its instructions. *)
type lowered = {
  parameters : Value_type.t list;
  results : Value_type.t list;
  locals : Value_type.t list;
  body : Wasm_instr.t array;
}

let finished ctx ~parameters =
  (* A void function's falling end releases its owners (never `_start`'s:
     the run ends there). *)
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
    return_to = Function_end; constants = B.create 4; proved_items = Program_facts.Node_table.create 4; unrolled_copies = 0;
    flat = B.create 4; flat_result; counters = []; owner_scopes = [ [] ]; temporaries = []; copy_depth = 0; walks = []; inline_context = Inlining.Cold }

(* A function's slots, made before its body is lowered (a `return` met
   before a site, in a loop, still releases it): one i64 local for each
   site of [owner]'s whose value never leaves it, Local or Passed_down,
   but a push's growth, whose runtime frees what it leaves. *)
let slots_made ctx ~owner =
  List.iter
    (fun (n, form) ->
      let slot = new_typed_local ctx Value_type.I64 in
      Hashtbl.replace ctx.slots n slot;
      ctx.released <- (slot, n, form) :: ctx.released)
    (List.rev (Hashtbl.find_all ctx.shared.released_sites owner))

let start shared (program : program) =
  let ctx = context shared ~is_start:true ~result:None ~next_local:0 in
  List.iter (statement ctx) program.statements;
  finished ctx ~parameters:[]

let top_function shared (f : Program_facts.top_function) =
  let definition = f.definition in
  let kinds = Array.of_list (Program_facts.parameter_kinds f) in
  let result = match f.signature with Some { result = Some shape; _ } -> Value_kind.of_shape shape | _ -> None in
  let values = shared.values in
  let records = shared.facts.records in
  (* Each parameter's kinds: a flat one's slots' (Value_records), in order. *)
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
  ctx.inline_context <- Inlining.standalone_of_function shared.inlining f;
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
  (* An `own` parameter is an owner of the function's outermost scope. *)
  List.iter (fun (binding, _, _) -> owner_declared ctx binding) parameter_slots;
  (* A Holding string parameter (String_counts: given an unstable value in
     the body) takes its unit at the entry, its caller's lent one. *)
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
