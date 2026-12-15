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

(* A routine as a module gets it: its body, or its stub. *)
type chosen = Body of t | Stub of t

(* The one home of the stub-or-body choice: [routine] whole when [wanted],
   else its stub. Runtime.wanted decides it for the block, and
   Arguments_runtime's uses for its routines. *)
let chosen ~wanted routine = if wanted then Body routine else Stub (stub routine)

(* The routine a module gets, body or stub. *)
let module_routine = function Body routine | Stub routine -> routine

(* A routine's locals past its [parameters], from its named locals and
   their types, by index: the one list a routine's names and its locals'
   types both come from. invalid_arg unless the indexes run from
   [parameters] on, one each. *)
let locals_by_index ~parameters (named : (int * Value_type.t) list) =
  let sorted = List.sort (fun (a, _) (b, _) -> compare a b) named in
  List.iteri
    (fun k (index, _) ->
      if index <> parameters + k then
        invalid_arg (Printf.sprintf "Runtime_routine.locals_by_index: local %d where %d belongs" index (parameters + k)))
    sorted;
  List.rev (List.rev_map snd sorted)
