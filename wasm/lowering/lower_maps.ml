(* A Map's and a Set's operations as instructions (the city-maps design's
   section 2), the one home of how the lowering meets Maps_runtime: a
   method call (Map_forms.call) and a walk's step. Lower hands each here
   through a writer, as Lower_traps' checks get an emitter. *)

open Wasm_backend

type writer = {
  code : Code.t;
  known : Value_kind.t -> Ast.expression -> unit;  (* Lower.known: a value lowered at its kind *)
  local : Value_type.t -> int;  (* a fresh local *)
  call : int -> unit;  (* a Maps_runtime routine, by its place in the group *)
  missing : Lexer.source_position -> found:int -> unit;  (* get's trap, at the call, on the entry's address in [found] *)
  dropped : (found:int -> unit) option;  (* a held Map's value a set or a delete drops, at the entry's address in [found] (0: none); None when nothing owns it *)
}

let add w instruction = Code.add w.code instruction
let numeric w op = add w (Wasm_instr.Numeric op)
let local_get w n = add w (Wasm_instr.Local_get (Local_index.of_int n))
let local_set w n = add w (Wasm_instr.Local_set (Local_index.of_int n))
let local_tee w n = add w (Wasm_instr.Local_tee (Local_index.of_int n))

(* A held Map's old value, before a set over its key or a delete of it:
   the entry found, and [dropped] given its address (Owned_frees' release
   point 4, freed at the drop). *)
let old_dropped w (v : Maps_runtime.variant) ~r ~k =
  match w.dropped with
  | None -> ()
  | Some dropped ->
      let found = w.local Value_type.I32 in
      add w (Wasm_instr.Local_get (Local_index.of_int r));
      add w (Wasm_instr.Numeric Numeric_op.I32_wrap_i64);
      add w (Wasm_instr.Local_get (Local_index.of_int k));
      w.call (Maps_runtime.routine v Maps_runtime.find_offset);
      add w (Wasm_instr.Local_set (Local_index.of_int found));
      dropped ~found

(* The collection's routines' variant: its key's kind and its entries'
   stride (a Map's 16 bytes, a Set's 8). *)
let variant (collection : Value_kind.t) : Maps_runtime.variant =
  let key shape : Maps_runtime.key =
    match (shape : Kava_types.shape) with
    | Text -> Text
    | Whole _ -> Whole
    | Number | Boolean | Big | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ -> invalid_arg "Lower_maps: a key of no key type"
  in
  match collection with
  | Map_boxed (k, _) -> { key = key k; stride = Maps_runtime.map_stride }
  | Set_boxed k -> { key = key k; stride = Maps_runtime.set_stride }
  | F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed _ | Object_boxed _ -> invalid_arg "Lower_maps: no Map or Set"

(* A Map's values' layout: an array's items' (Item_layout), the one home of
   a value's 8 bytes. *)
let value_layout (collection : Value_kind.t) =
  match collection with
  | Map_boxed (_, value) -> (
      match Item_layout.of_item value with Some layout -> layout | None -> invalid_arg "Lower_maps: a value of no layout")
  | F64 | I64 | Boolean_i32 | Text_boxed | Array_boxed _ | Object_boxed _ | Set_boxed _ -> invalid_arg "Lower_maps: the values of no Map"

let value_offset = 8

(* The value of the entry whose address is on the stack, as its kind. *)
let value_loaded w (collection : Value_kind.t) =
  let layout = value_layout collection in
  add w (Wasm_instr.Load (Item_layout.load layout ~offset:value_offset));
  if layout = Item_layout.Integer_doubles then numeric w Numeric_op.I64_trunc_sat_f64_s

(* The record's address of the boxed collection in local [r]. *)
let record_pushed w r =
  local_get w r;
  numeric w Numeric_op.I32_wrap_i64

(* The method call [c], its receiver, its key and set's value lowered in
   that order (the design's 3.9), each into a local, then its routine: get
   finds and traps on a missing key; set slots the key, then stores the
   value (computed before the slot, so a value that grows the Map never
   writes into a block the growth freed); add slots; has finds; delete
   removes. Leaves the answer and gives its kind: set's and add's the
   collection, has's and delete's a boolean. *)
let called w (c : Map_forms.call) : Value_kind.t =
  let v = variant c.collection in
  let key_kind, value_kind = Map_forms.kinds c.collection in
  let r = w.local Value_type.I64 and k = w.local Value_type.I64 in
  w.known c.collection c.receiver;
  local_set w r;
  w.known key_kind c.key;
  local_set w k;
  let routine offset = w.call (Maps_runtime.routine v offset) in
  match c.operation, c.value, value_kind with
  | Get, _, Some kind ->
      let found = w.local Value_type.I32 in
      record_pushed w r;
      local_get w k;
      routine Maps_runtime.find_offset;
      local_set w found;
      w.missing c.position ~found;
      local_get w found;
      value_loaded w c.collection;
      kind
  | Put, Some value, Some kind ->
      let layout = value_layout c.collection in
      w.known kind value;
      if layout = Item_layout.Integer_doubles then numeric w Numeric_op.F64_convert_i64_s;
      let x = w.local (if layout = Item_layout.Integer_doubles then Value_type.F64 else Value_kind.value_type kind) in
      local_set w x;
      old_dropped w v ~r ~k;
      record_pushed w r;
      local_get w k;
      routine Maps_runtime.slot_offset;
      local_get w x;
      add w (Wasm_instr.Store (Item_layout.store layout ~offset:value_offset));
      local_get w r;
      c.collection
  | Add, _, _ ->
      record_pushed w r;
      local_get w k;
      routine Maps_runtime.slot_offset;
      add w Wasm_instr.Drop;
      local_get w r;
      c.collection
  | Has, _, _ ->
      record_pushed w r;
      local_get w k;
      routine Maps_runtime.find_offset;
      add w (Wasm_instr.I32_const (Wasm_i32.of_int32 0l));
      numeric w Numeric_op.I32_ne;
      Value_kind.Boolean_i32
  | Delete, _, _ ->
      old_dropped w v ~r ~k;
      record_pushed w r;
      local_get w k;
      routine Maps_runtime.remove_offset;
      Value_kind.Boolean_i32
  | (Get | Put), _, _ -> invalid_arg "Lower_maps: a Map's get or set with no value"

(* A walk's step (Lower's for-of over a Map or a Set): past the last entry
   written, [exit] (a br_if); else the entry's address into [entry], the
   place moved on, and a tombstone skipped by [skip] (a br_if to the loop's
   top). The record's used count and entries' address are read again each
   step: the body may grow the collection. *)
let walk_step w (collection : Value_kind.t) ~record ~place ~entry ~exit ~skip =
  let v = variant collection in
  let i32 n = add w (Wasm_instr.I32_const (Wasm_i32.of_int32 (Int32.of_int n))) in
  local_get w place;
  record_pushed w record;
  add w (Wasm_instr.Load (Memory_access.load Memory_access.I32_load ~align:2 ~offset:Maps_runtime.used_offset));
  numeric w Numeric_op.I32_ge_u;
  exit ();
  record_pushed w record;
  add w (Wasm_instr.Load (Memory_access.load Memory_access.I32_load ~align:2 ~offset:Maps_runtime.entries_offset));
  local_get w place;
  i32 v.stride;
  numeric w Numeric_op.I32_mul;
  numeric w Numeric_op.I32_add;
  local_set w entry;
  local_get w place;
  i32 1;
  numeric w Numeric_op.I32_add;
  local_set w place;
  local_get w entry;
  add w (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:0));
  add w (Wasm_instr.I64_const (Maps_runtime.tombstone v.key));
  numeric w Numeric_op.I64_eq;
  skip ()

(* The key of the entry at [entry], its boxed string or its i64. *)
let key_loaded w ~entry =
  local_get w entry;
  add w (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:0))

(* The size of the collection on the stack, an i64. *)
let size w =
  numeric w Numeric_op.I32_wrap_i64;
  add w (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:Maps_runtime.size_offset))
