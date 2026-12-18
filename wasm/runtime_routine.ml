type t = {
  signature : Wasm_module.function_type;
  locals : Value_type.t list;
  body : Wasm_instr.t list;
}

let stub routine = { routine with locals = []; body = [ Wasm_instr.Unreachable ] }

type chosen = Body of t | Stub of t

let chosen ~wanted routine = if wanted then Body routine else Stub (stub routine)

let module_routine = function Body routine | Stub routine -> routine

let locals_by_index ~parameters (named : (int * Value_type.t) list) =
  let sorted = List.sort (fun (a, _) (b, _) -> compare a b) named in
  List.iteri
    (fun k (index, _) ->
      if index <> parameters + k then
        invalid_arg (Printf.sprintf "Runtime_routine.locals_by_index: local %d where %d belongs" index (parameters + k)))
    sorted;
  List.rev (List.rev_map snd sorted)
