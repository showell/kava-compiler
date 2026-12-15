(* The export boundary (the wasm design's 2.2, F2 and D15): the top-level
   functions a page calls, each exported under its own name, as the Roc's
   js-to-wasm `exports=` does (wasm/README.md there, "The browser's calling
   convention"). The one home of what crosses it:

   - a parameter: an integer (i32 or i64) as an i64, a number as an f64,
     an array or an object as its NaN-boxed i64, whose low 32 bits are its
     record's address (the page reads an array's items in place);
   - a result: a number as an f64, an array or an object boxed, and an
     integer converted to an f64 at the export (D15; exact, since kava's
     integers are within +-(2^53 - 1)), so an integer answer crosses as the
     Roc's did: its function stays as Lower made it, and the export names
     a wrapper, appended after every other code so no index moves, that
     calls it and converts;
   - a string or a boolean is refused by name: no page passes or reads one
     (no export answers a string, the Roc's README holds).

   With any export, global 0, the heap's next address, is exported too, as
   `heap`, which the page sets back before each call. *)

type refusal = Lower_refusals.refusal

let refuse what position = raise (Lower_refusals.Refused { what; position })

(* The names the module's own exports take (Program_module). *)
let reserved = [ "main"; "_start"; "memory"; "heap" ]

let crosses (kind : Value_kind.t) =
  match kind with
  | I64 | F64 | Array_boxed _ | Object_boxed _ -> true
  | Boolean_i32 | Text_boxed -> false

(* The export [name]'s function: its order among the top-level functions
   and itself. *)
let function_named (facts : Program_facts.t) name =
  let rec find order = function
    | [] -> None
    | (f : Program_facts.top_function) :: rest -> if f.definition.name = name then Some (order, f) else find (order + 1) rest
  in
  find 0 facts.function_order

let boundary_refused name position =
  refuse (Printf.sprintf "a string or a boolean crossing the export `%s` (a page passes and reads numbers, integers and arrays)" name) position

(* Each export names a top-level function, once, whose parameters and
   result cross the boundary; or the first refusal. *)
let check (facts : Program_facts.t) : (unit, refusal) result =
  match
    List.iteri
      (fun i name ->
        if List.mem name reserved then refuse (Printf.sprintf "the export `%s`, a name the module's own exports take" name) None;
        if List.mem name (List.filteri (fun j _ -> j < i) facts.exports) then refuse (Printf.sprintf "the export `%s`, named twice" name) None;
        match function_named facts name with
        | None -> refuse (Printf.sprintf "the export `%s`, which names no top-level function" name) None
        | Some (_, f) ->
            let position = Some f.definition.position in
            List.iter
              (function Some kind when crosses kind -> () | _ -> boundary_refused name position)
              (Program_facts.parameter_kinds f);
            (match f.signature with
             | Some { result = None; _ } -> ()
             | Some { result = Some shape; _ } -> (
                 match Value_kind.of_shape shape with Some kind when crosses kind -> () | _ -> boundary_refused name position)
             | None -> boundary_refused name position))
      facts.exports
  with
  | () -> Ok ()
  | exception Lower_refusals.Refused r -> Error r

(* What the module exports past `main`, `_start` and `memory`: each name
   with the function index it names, and the wrappers that convert an
   integer result, numbered from [first_wrapper] in order. [functions] is
   Lower's top-level functions, in written order. *)
type boundary = { named : (string * int) list; wrappers : (string * Lower.lowered) list }

let boundary (facts : Program_facts.t) ~start_index ~(functions : Lower.lowered list) ~first_wrapper =
  let functions = Array.of_list functions in
  let named, wrappers, _ =
    List.fold_left
      (fun (named, wrappers, next) name ->
        match function_named facts name with
        | None -> invalid_arg "Lower_exports: an export Lower_exports.check let through"
        | Some (order, f) ->
            let index = start_index + 1 + order in
            let lowered = functions.(order) in
            let integer_result =
              match f.signature with
              | Some { result = Some shape; _ } -> Value_kind.of_shape shape = Some Value_kind.I64
              | _ -> false
            in
            if integer_result then
              let body =
                Array.of_list
                  (Long_lists.append
                     (Long_lists.mapi (fun i _ -> Wasm_instr.Local_get (Local_index.of_int i)) lowered.parameters)
                     [ Wasm_instr.Call (Func_index.of_int index); Wasm_instr.Numeric Numeric_op.F64_convert_i64_s ])
              in
              let wrapper : Lower.lowered = { parameters = lowered.parameters; results = [ Value_type.F64 ]; locals = []; body } in
              ((name, next) :: named, (name, wrapper) :: wrappers, next + 1)
            else ((name, index) :: named, wrappers, next))
      ([], [], first_wrapper) facts.exports
  in
  { named = List.rev named; wrappers = List.rev wrappers }
