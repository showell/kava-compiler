(* One routine of the runtime block (the wasm design's tier R): its type,
   its locals past its parameters, and its body. The routines are written
   line for line from roc-js-interpreter's wasm/roc (Strings.Routine), in
   Wasm_instr directly, branches by depth as there. *)

type t = {
  signature : Wasm_module.function_type;
  locals : Value_type.t list;
  body : Wasm_instr.t list;
}

(* A routine no path reaches: its type kept, no locals, its body the one
   instruction unreachable (Printing.roc's unreachable_routine). *)
let stub routine = { routine with locals = []; body = [ Wasm_instr.Unreachable ] }

let is_stub routine = routine.locals = [] && routine.body = [ Wasm_instr.Unreachable ]
