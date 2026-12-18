type writer = { code : Code.t; address : unit -> unit; push : unit -> unit; append_guard : (unit -> unit) option }

let page_append_trap_text =
  "kava: a page's call stored an item at the length of an array it didn't make, growing it: the page's heap reset would hand the new room out again, so make the array's room in `_start`"

let add (w : writer) instruction = Code.add w.code instruction
let local_get w n = add w (Wasm_instr.Local_get (Local_index.of_int n))

let held w layout value =
  local_get w value;
  if layout = Item_layout.Integer_doubles then add w (Wasm_instr.Numeric Numeric_op.F64_convert_i64_s)

let stored (w : writer) layout ~proved ~array ~index ~value =
  if proved then begin
    w.address ();
    held w layout value;
    add w (Wasm_instr.Store (Item_layout.store layout ~offset:0))
  end
  else begin
  local_get w index;
  local_get w array;
  add w (Wasm_instr.Numeric Numeric_op.I32_wrap_i64);
  add w (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:Memory_layout.record_length_offset));
  add w (Wasm_instr.Numeric Numeric_op.I64_lt_u);
  let inside = Code.if_ w.code Block_type.Empty in
  w.address ();
  held w layout value;
  add w (Wasm_instr.Store (Item_layout.store layout ~offset:0));
  Code.else_ w.code inside;
  Option.iter (fun guard -> guard ()) w.append_guard;
  local_get w array;
  held w layout value;
  w.push ();
  add w Wasm_instr.Drop;
  Code.end_ w.code inside
  end
