(* An item's store, `a[i] = v`, after its trap check (Lower_traps.item_checked
   with Stored, which leaves the index at most the array's length): the one
   home of the store's instructions. An index below the length writes the
   item where it lies, with no call; the one other index, the length,
   appends it by the layout's push routine.

   Before, every store called the layout's store routine (Arrays_runtime's
   storing_instructions), which took its index as a double, tested it again
   (at least 0, below the length, whole) and only then wrote the item: in
   fib's addInto that call was 30% of the run (the fib-array-stores study,
   2026-12-16). The old js-to-wasm compiler wrote the same shape as this one
   (roc-js-interpreter's wasm/roc), the routine past its inside test. *)

(* What a store needs of the function being lowered: its code, the
   instructions that leave the item's address (Lower's item_address, the
   one home of an item's place), the call of the layout's push, and, for a
   store in a page whose array a frame may not have made
   (Lower_exports.page_checked), the guard its append runs first: a trap
   while a frame runs (Lower's frame flag), nothing while `_start` does,
   whose own arrays are its to grow. *)
type writer = { code : Code.t; address : unit -> unit; push : unit -> unit; append_guard : (unit -> unit) option }

(* The append guard's trap text in a page: the page contract's runtime
   half. Proposed text, the owner's to approve. *)
let page_append_trap_text =
  "kava: a page's call stored an item at the length of an array it didn't make, growing it: the page's heap reset would hand the new room out again, so make the array's room in `_start`"

let add (w : writer) instruction = Code.add w.code instruction
let local_get w n = add w (Wasm_instr.Local_get (Local_index.of_int n))

(* The value in local [value], as the layout holds it: an i32[]'s integer as
   its double. *)
let held w layout value =
  local_get w value;
  if layout = Item_layout.Integer_doubles then add w (Wasm_instr.Numeric Numeric_op.F64_convert_i64_s)

(* `a[i] = v`: the array's boxed value in local [array], the i64 index in
   local [index], the value in local [value] as its item kind; [proved]
   when Loop_spans proved the index inside the array, so the item is
   written where it lies with no test. Leaves nothing. *)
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
