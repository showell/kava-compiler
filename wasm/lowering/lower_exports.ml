type refusal = Lower_refusals.refusal

let refuse what position = raise (Lower_refusals.Refused { what; position; kind = Lowering_gap })

let main_name = "main"
let start_name = "_start"
let memory_name = "memory"
let heap_name = "heap"
let reserved = [ main_name; start_name; memory_name; heap_name ]

let crossing (kind : Value_kind.t) =
  match kind with
  | Integer | Number -> Ok ()
  | Array item -> (
      match Item_layout.of_item item with
      | Some (Doubles | Integer_doubles) -> Ok ()
      | _ -> Error (Printf.sprintf "an array of %s" (Kava_types.spelling item)))
  | Object _ -> Error "an object"
  | Map _ -> Error "a Map"
  | Set _ -> Error "a Set"
  | Boolean -> Error "a boolean"
  | Text -> Error "a string"

let function_named (facts : Program_facts.t) name =
  let rec find order = function
    | [] -> None
    | (f : Program_facts.top_function) :: rest -> if f.definition.name = name then Some (order, f) else find (order + 1) rest
  in
  find 0 facts.function_order

let boundary_refused name what position =
  refuse
    (Printf.sprintf "%s crossing the export `%s` (a page passes and reads numbers, integers and arrays of number or i32)" what name)
    position

let result_shape (f : Program_facts.top_function) = match f.signature with Some { result; _ } -> Typing_facts.result_shape result | None -> None

let check (facts : Program_facts.t) : (unit, refusal) result =
  let named = Hashtbl.create 16 in
  match
    List.iter
      (fun name ->
        if List.mem name reserved then refuse (Printf.sprintf "the export `%s`, a name the module's own exports take" name) None;
        if Hashtbl.mem named name then refuse (Printf.sprintf "the export `%s`, named twice" name) None;
        Hashtbl.replace named name ();
        match function_named facts name with
        | None -> refuse (Printf.sprintf "the export `%s`, which names no top-level function" name) None
        | Some (_, f) ->
            let position = Some f.definition.position in
            let crosses kind = match kind with Some kind -> crossing kind | None -> Error "a value of no kind" in
            List.iter
              (fun kind -> match crosses kind with Ok () -> () | Error what -> boundary_refused name what position)
              (Program_facts.parameter_kinds f);
            if f.signature = None then boundary_refused name "a function of no signature" position;
            match result_shape f with
            | None -> ()
            | Some shape -> (match crosses (Value_kind.of_shape shape) with Ok () -> () | Error what -> boundary_refused name what position))
      facts.exports;
    List.iter
      (fun name ->
        if not (Hashtbl.mem named name) then
          refuse
            (Printf.sprintf "the keep export `%s`, which is not among the exports (keep names the exports the page calls in the frame whose memory it keeps)" name)
            None)
      facts.keep
  with
  | () -> Ok ()
  | exception Lower_refusals.Refused r -> Error r

type boundary = {
  named : (string * int) list;
  wrappers : (string * Lower.lowered) list;
  integer_answers : string list;
}

let parameter_integer_type (p : Typing_facts.parameter) =
  match p.shape with Some (Kava_types.Whole integer_type) -> Some integer_type | _ -> None

let overflow_message ~file integer_type (p : Typing_facts.parameter) =
  Printf.sprintf "kava: %s overflow: `%s` (%s)" (match integer_type with Kava_integers.I32 -> "i32" | I64 -> "i64") p.name (Trap_texts.place_text ~file p.position)

let wrapper shared ~file ~index ~(lowered : Lower.lowered) ~(f : Program_facts.top_function) ~integer_result =
  let ctx = Lower.context shared ~is_start:false ~result:None ~next_local:(List.length lowered.parameters) in
  let e = Lower.emitter ctx in
  let parameters = match f.signature with Some s -> s.parameters | None -> [] in
  List.iteri
    (fun i (p : Typing_facts.parameter) ->
      match parameter_integer_type p with
      | Some integer_type ->
          Lower_traps.local_get e i;
          Lower_traps.range_checked_with e (overflow_message ~file integer_type p) integer_type;
          Lower_traps.add e Wasm_instr.Drop
      | None -> ())
    parameters;
  List.iteri (fun i _ -> Lower_traps.local_get e i) lowered.parameters;
  Lower_traps.add e (Wasm_instr.Call (Func_index.of_int index));
  if integer_result then Lower_traps.numeric e Numeric_op.F64_convert_i64_s;
  let made = Lower.finished ctx ~parameters:lowered.parameters in
  { made with results = (if integer_result then [ Value_type.F64 ] else lowered.results) }

let boundary shared ~file (facts : Program_facts.t) ~start_index ~(functions : Lower.lowered list) ~first_wrapper =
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
              match result_shape f with Some shape -> Value_kind.of_shape shape = Some Value_kind.Integer | None -> false
            in
            let integer_parameter =
              match f.signature with
              | Some s -> List.exists (fun (p : Typing_facts.parameter) -> parameter_integer_type p <> None) s.parameters
              | None -> false
            in
            if integer_result || integer_parameter then
              ((name, next) :: named, (name, wrapper shared ~file ~index ~lowered ~f ~integer_result) :: wrappers, next + 1)
            else ((name, index) :: named, wrappers, next))
      ([], [], first_wrapper) facts.exports
  in
  let integer_answers =
    List.filter
      (fun name ->
        match function_named facts name with
        | Some (_, f) -> (match result_shape f with Some shape -> Value_kind.of_shape shape = Some Value_kind.Integer | None -> false)
        | None -> false)
      facts.exports
  in
  { named = List.rev named; wrappers = List.rev wrappers; integer_answers }

let section ~start_index (boundary : boundary) : Wasm_module.export list =
  let start = Wasm_module.Function (Func_index.of_int start_index) in
  Long_lists.append
    [ { Wasm_module.export_name = main_name; target = start };
      { export_name = start_name; target = start };
      { export_name = memory_name; target = Memory (Memory_index.of_int 0) } ]
    (if boundary.named = [] then []
     else
       Long_lists.append
         (Long_lists.map (fun (name, index) -> { Wasm_module.export_name = name; target = Function (Func_index.of_int index) }) boundary.named)
         [ { export_name = heap_name; target = Global (Global_index.of_int 0) } ])

let page_checked (read : Kava_program.read) (facts : Program_facts.t) : (Ast.expression list, refusal) result =
  if not (Program_facts.is_exported facts) then Ok []
  else begin
    let values = Value_records.of_program read facts in
    let whole = Escapes.of_program read facts ~answers:(Value_records.escapes_answers values) in
    let reached = Hashtbl.create 16 in
    let rec visit = function
      | [] -> ()
      | name :: rest ->
          if Hashtbl.mem reached name then visit rest
          else begin
            Hashtbl.replace reached name ();
            visit (List.rev_append (Escapes.callees whole name) rest)
          end
    in
    visit facts.exports;
    let escapes = Escapes.of_frames read facts ~answers:(Value_records.escapes_answers values) ~reached:(Hashtbl.fold (fun name () names -> name :: names) reached []) in
    let is_kept_globally (reason : Escapes.reason) : bool =
      match reason with Into_global | Into_page_array -> true | _ -> false
    in
    match
      List.find_opt
        (fun (s : Escapes.site) ->
          Hashtbl.mem reached s.owner
          && match s.outcome with Escapes reasons -> List.exists is_kept_globally reasons | Local | Passed_down -> false)
        (Escapes.sites escapes)
    with
    | None -> Ok (Escapes.trapped_appends escapes)
    | Some s ->
        let reasons = match s.outcome with Escapes reasons -> reasons | Local | Passed_down -> [] in
        let remedy = if List.mem Escapes.Into_page_array reasons then "make it in `_start`, or grow it in a keep export" else "make it in `_start`" in
        Error
          { what =
              Printf.sprintf
                "a value made during a page's call and kept where `_start`'s values live (a %s in `%s`: %s); the page's heap reset would hand its bytes out again, so %s"
                (Escapes.form_text s.form) s.owner (String.concat ", " (List.rev (List.rev_map Escapes.reason_text reasons))) remedy;
            position = (match s.position with Some p -> Some p | None -> s.near);
            kind = Page_contract }
  end
