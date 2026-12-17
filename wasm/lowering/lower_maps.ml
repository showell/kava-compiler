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
  counted : bool;  (* the module counts strings (String_counts): a string key or value the Map keeps takes a unit, one it lets go is dropped *)
  text_shared : unit -> unit;  (* the boxed string on the stack given a holder more, left on the stack *)
  text_dropped : unit -> unit;  (* the boxed string on the stack given a holder fewer *)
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
    | Number | Boolean | Big | Array_of _ | Record _ | Instance _ | Map_of _ | Set_of _ | Union _ -> invalid_arg "Lower_maps: a key of no key type"
  in
  match collection with
  | Map (k, _) -> { key = key k; stride = Maps_runtime.map_stride }
  | Set k -> { key = key k; stride = Maps_runtime.set_stride }
  | Number | Integer | Boolean | Text | Array _ | Object _ -> invalid_arg "Lower_maps: no Map or Set"

(* A Map's values' layout: an array's items' (Item_layout), the one home of
   a value's 8 bytes. *)
let value_layout (collection : Value_kind.t) =
  match collection with
  | Map (_, value) -> (
      match Item_layout.of_item value with Some layout -> layout | None -> invalid_arg "Lower_maps: a value of no layout")
  | Number | Integer | Boolean | Text | Array _ | Object _ | Set _ -> invalid_arg "Lower_maps: the values of no Map"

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

(* A key slotted (Maps_runtime's slot). When neither its key nor its value
   is a counted string: the entry's address left on the stack, None. Else
   the entry's address and whether the key was inserted (the record's used
   count moved: sound only because a Map never reclaims a tombstone, so an
   insert always takes a new entry; Maps_runtime's header says so, and a
   compaction added there must answer "inserted" from slot instead) in two
   locals, and an inserted string key shared (a Map
   keeps its own key when it holds one already, as JavaScript's does). *)
let slotted w (v : Maps_runtime.variant) ~r ~k ~counted_key ~counted_value =
  let slot () = record_pushed w r; local_get w k; w.call (Maps_runtime.routine v Maps_runtime.slot_offset) in
  if not (counted_key || counted_value) then begin slot (); None end
  else begin
    let before = w.local Value_type.I32 and entry = w.local Value_type.I32 and inserted = w.local Value_type.I32 in
    let used () = record_pushed w r; add w (Wasm_instr.Load (Memory_access.load Memory_access.I32_load ~align:2 ~offset:Maps_runtime.used_offset)) in
    used ();
    local_set w before;
    slot ();
    local_set w entry;
    used ();
    local_get w before;
    numeric w Numeric_op.I32_ne;
    local_set w inserted;
    if counted_key then begin
      local_get w inserted;
      let label = Code.if_ w.code Block_type.Empty in
      local_get w k;
      w.text_shared ();
      add w Wasm_instr.Drop;
      Code.end_ w.code label
    end;
    Some (entry, inserted)
  end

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
      let x = w.local (if layout = Item_layout.Integer_doubles then Value_type.F64 else Kind_value_type.of_kind kind) in
      local_set w x;
      old_dropped w v ~r ~k;
      let counted_value = w.counted && kind = Value_kind.Text in
      (match slotted w v ~r ~k ~counted_key:(w.counted && key_kind = Value_kind.Text) ~counted_value with
       | None ->
           local_get w x;
           add w (Wasm_instr.Store (Item_layout.store layout ~offset:value_offset))
       | Some (entry, inserted) ->
           (* A string value replaced: the old one dropped after the store. *)
           let old = w.local Value_type.I64 in
           if counted_value then begin
             local_get w inserted;
             let label = Code.if_ w.code (Block_type.Value Value_type.I64) in
             add w (Wasm_instr.I64_const 0L);
             Code.else_ w.code label;
             local_get w entry;
             add w (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:value_offset));
             Code.end_ w.code label;
             local_set w old
           end;
           (* The Map keeps the value: one holder more, before the old one
              (perhaps the same string) is dropped. *)
           local_get w entry;
           local_get w x;
           if counted_value then w.text_shared ();
           add w (Wasm_instr.Store (Item_layout.store layout ~offset:value_offset));
           if counted_value then begin local_get w old; w.text_dropped () end);
      local_get w r;
      c.collection
  | Add, _, _ ->
      (match slotted w v ~r ~k ~counted_key:(w.counted && key_kind = Value_kind.Text) ~counted_value:false with
       | None -> add w Wasm_instr.Drop
       | Some _ -> ());
      local_get w r;
      c.collection
  | Has, _, _ ->
      record_pushed w r;
      local_get w k;
      routine Maps_runtime.find_offset;
      add w (Wasm_instr.I32_const (Wasm_i32.of_int32 0l));
      numeric w Numeric_op.I32_ne;
      Value_kind.Boolean
  | Delete, _, _ ->
      old_dropped w v ~r ~k;
      let counted_key = w.counted && key_kind = Value_kind.Text in
      let counted_value = w.counted && value_kind = Some Value_kind.Text in
      if counted_key || counted_value then begin
        (* The entry's strings, read before the remove (its key word becomes
           a tombstone; a value word is set 0, so a release drops it once),
           dropped after it. *)
        let found = w.local Value_type.I32 and key_word = w.local Value_type.I64 and value_word = w.local Value_type.I64 and answer = w.local Value_type.I32 in
        (* Both words 0 first: a delete of a missing key, a site met again
           in a loop, drops nothing (a local keeps its last pass's value). *)
        add w (Wasm_instr.I64_const 0L);
        local_set w key_word;
        add w (Wasm_instr.I64_const 0L);
        local_set w value_word;
        record_pushed w r;
        local_get w k;
        routine Maps_runtime.find_offset;
        local_tee w found;
        let label = Code.if_ w.code Block_type.Empty in
        if counted_key then begin
          local_get w found;
          add w (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:0));
          local_set w key_word
        end;
        if counted_value then begin
          local_get w found;
          add w (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:value_offset));
          local_set w value_word;
          local_get w found;
          add w (Wasm_instr.I64_const 0L);
          add w (Wasm_instr.Store (Memory_access.store Memory_access.I64_store ~align:3 ~offset:value_offset))
        end;
        Code.end_ w.code label;
        record_pushed w r;
        local_get w k;
        routine Maps_runtime.remove_offset;
        local_set w answer;
        if counted_key then begin local_get w key_word; w.text_dropped () end;
        if counted_value then begin local_get w value_word; w.text_dropped () end;
        local_get w answer
      end
      else begin
        record_pushed w r;
        local_get w k;
        routine Maps_runtime.remove_offset
      end;
      Value_kind.Boolean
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
