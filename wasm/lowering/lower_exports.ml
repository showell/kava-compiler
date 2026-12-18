(* The export boundary (the wasm design's 2.2, F2 and D15): the top-level
   functions a page calls, each exported under its own name, as the Roc's
   js-to-wasm `exports=` does (wasm/README.md there, "The browser's calling
   convention"). The one home of the module's export section and of what
   crosses it:

   - a parameter: an integer (i32 or i64) as an i64, a number as an f64,
     an array as its NaN-boxed i64, whose low 32 bits are its record's
     address. An integer parameter is range-checked on entry: the page's
     BigInt can be any i64, and past its type's range (i32's, or i64's
     +-(2^53 - 1), which every check and Range_facts assume of an i64) the
     call traps with kava's overflow text for its type, at the parameter's
     place;
   - a result: a number as an f64, an array boxed, and an integer converted
     to an f64 at the export (D15; exact, since kava's integers are within
     +-(2^53 - 1)), as the Roc's did;
   - an array only of number or i32 items, whose items are doubles (Item_layout's
     Doubles and Integer_doubles), since the page reads them in place as a
     Float64Array. Every other array (a boolean[]'s bytes, an i64[]'s words,
     an array of values), an object, a string and a boolean are refused by
     name: no page passes or reads one.

   Where a function's own signature isn't its boundary (an i32 parameter, an
   integer result), its function stays as Lower made it, and the export
   names a wrapper, appended after every other code so no index moves, that
   checks, calls it and converts.

   The module's own exports come first: `main` and `_start` (one
   function), `memory`; then each name the caller gave and, with any,
   `heap` (global 0, the heap's next address).

   The page's contract, which the lowering checks. The page
   calls `_start` once, reads `heap`, makes its buffer once a size, and
   before each frame sets `heap` back to just past the buffer (to `_start`'s
   mark for a new size). So:
   - anything a page keeps across frames must be allocated by `_start`
     (the program's top level, as corner's HELD and its fonts are, warmed
     by the program's own calls) or in the keep frame, the frame whose
     memory the page keeps (its buffer's): the caller names the exports
     the page calls there, the keep set (kava_to_wasm's `keep=a,b`);
   - an array a page passes an export lives below the page's mark, as
     `_start`'s values do, so a frame may write its items in place but
     never grow it (a push moves its items to a new block, which the next
     heap reset hands out again); a keep export alone may grow its
     parameter, which the keep frame made;
   - the page's half, which the compiler takes on trust: a keep export
     that is handed an array is called only in the keep frame (in any
     other frame its growth would be lost at the next reset; the harness,
     checks/wasm_pages.mjs, holds every page it drives to this);
   - a value an export allocates during a frame and stores in a global (a
     top-level binding, or an array or object `_start` made) is lost at the
     page's next heap reset: its bytes are handed out again;
   - W8's page_checked (below, from Escapes' frames context) finds what
     breaks it: a site in a function an export reaches whose value may be
     kept where `_start`'s values live (Into_global), a push's growth of
     a `_start` array or of an array the page passed an export outside
     the keep set, or a put's of a `_start` Map or Set, among them.
     Program_module refuses such a module. *)

type refusal = Lower_refusals.refusal

let refuse what position = raise (Lower_refusals.Refused { what; position; kind = Lowering_gap })

(* The module's own exports' names, the one home of them: Program_module's
   export section reads these, and no caller's export may take one. *)
let main_name = "main"
let start_name = "_start"
let memory_name = "memory"
let heap_name = "heap"
let reserved = [ main_name; start_name; memory_name; heap_name ]

(* Whether [kind] crosses the boundary; or the refusal's words for it. *)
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

(* The export [name]'s function: its order among the top-level functions
   and itself. *)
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

(* Each export names a top-level function, once, whose parameters and
   result cross the boundary; or the first refusal. *)
let check (facts : Program_facts.t) : (unit, refusal) result =
  (* The names before this one, in a table: not a scan of them at each. *)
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
    (* The keep set names exports: one it names past them is a caller's
       slip, never a page's. *)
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

(* What the module exports past its own: each name with the function index
   it names, and the wrappers, numbered from [first_wrapper] in order.
   [functions] is Lower's top-level functions, in written order. *)
type boundary = {
  named : (string * int) list;
  wrappers : (string * Lower.lowered) list;
  integer_answers : string list;  (* the exports whose integer answer crosses as an f64 *)
}

(* The integer type of an integer parameter; None for any other. *)
let parameter_integer_type (p : Typing_facts.parameter) =
  match p.shape with Some (Kava_types.Whole integer_type) -> Some integer_type | _ -> None

let overflow_message ~file integer_type (p : Typing_facts.parameter) =
  Printf.sprintf "kava: %s overflow: `%s` (%s)" (match integer_type with Kava_integers.I32 -> "i32" | I64 -> "i64") p.name (Trap_texts.place_text ~file p.position)

(* The wrapper of the function at [index]: each integer parameter
   range-checked in order, then the call, then an integer answer converted. *)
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

(* The module's export section, as the Roc's js-to-wasm ordered it. *)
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

(* Program_module's check of every module with exports. It reads the frames' own escape
   facts (Escapes.of_frames), never the whole program's: there a function
   `_start` calls to build a global (campfire's vec3, queens' beat_event)
   has its return class joined with that global, and every frame's call
   of it would read as "into a global". The frames' walk leaves
   `_start`'s statements out and reaches `_start`'s values only through
   the top-level bindings, so this check builds it here and no caller
   can hand it the wrong context. One more unification, for a module
   with exports alone.

   The page's contract, checked (the header's last rule): in a module with
   exports, no site in a function an export reaches (its own or any it
   calls, `_start` aside) may be kept where `_start`'s values live, since
   the page's next heap reset hands its bytes out again. The first such
   site in written order is refused, with its form, its function and why.

   Its answer when kept: the item stores (`a[i] = v`) whose receiver the
   frames' walk can't show a frame made (Escapes.trapped_appends). Such a
   store writes in place below the length, as every page in the corpus
   does into its `_start` scratch arrays, but no fact here bounds its
   index below the length, so its append arm, at the length, traps during a frame (never in `_start`, which runs the same code) with
   Item_stores.page_append_trap_text (Lower's item_stored): the contract's runtime half. *)
let page_checked (read : Kava_program.read) (facts : Program_facts.t) : (Ast.expression list, refusal) result =
  if not (Program_facts.is_exported facts) then Ok []
  else begin
    (* The whole program's call graph finds what the exports reach; the
       frames' walk then reads those functions alone. *)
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
