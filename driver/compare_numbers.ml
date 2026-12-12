(* Hand-written, not generated. The VM's V1 compare against `vm-numbers 1`
   (docs/VM.md, lane 3): every line of oracles/vm/numbers/<group>.txt,
   which oracles/roc/NumberDump.roc printed (its header says the format),
   has its call made again here, on the inputs read back from the line, and
   its line written again, byte for byte. ValueRules' functions are the
   transpiled V1's (generated/value_rules.ml); the Math lambdas and the
   turtle's heading and direction are BuiltinRules' and Canvas's, copied
   here as NumberDump.roc copies them, over the library's F64, which
   BuiltinRules and Canvas will call once transpiled (V3, V4).

     compare_numbers.exe <oracles/vm/numbers>

   It prints `numbers: N of M match`, then each group's count and every
   differing function with its count, then the first differing lines (20 at
   most), and exits 1 when any differs or none was compared. *)

let read path = In_channel.with_open_bin path In_channel.input_all
let groups = [ "arithmetic"; "values"; "math"; "turtle" ]
(* Roc's F64.to_bits, as NumberDump.roc prints: every NaN is the canonical
   quiet NaN's bits (Builtin.roc), whatever the hardware's sign and payload
   (x86's `0.0 /. 0.0` is fff8...); JavaScript can't tell NaNs apart. *)
let hex x = if Float.is_nan x then "7ff8000000000000" else Printf.sprintf "%016Lx" (Int64.bits_of_float x)

let float_of_arg arg =
  if String.length arg = 18 && String.sub arg 0 2 = "f:" then Int64.float_of_bits (Int64.of_string ("0x" ^ String.sub arg 2 16))
  else failwith ("not a float argument: " ^ arg)

let int_of_arg arg =
  if String.length arg > 2 && String.sub arg 0 2 = "u:" then int_of_string (String.sub arg 2 (String.length arg - 2))
  else failwith ("not a whole argument: " ^ arg)

(* NumberDump.roc's `escaped`: `\`, a line break and a tab. *)
let escaped text =
  let b = Buffer.create (String.length text) in
  String.iter
    (function '\\' -> Buffer.add_string b "\\\\" | '\n' -> Buffer.add_string b "\\n" | '\t' -> Buffer.add_string b "\\t" | c -> Buffer.add_char b c)
    text;
  Buffer.contents b

let number_text x = Printf.sprintf "n:%s\t%s" (hex x) (escaped (Number_text.number_text x))
let bool_text b = if b then "b:true" else "b:false"

let value_text = function
  | Heap.Number x -> number_text x
  | Heap.Boolean b -> bool_text b
  | _ -> failwith "arithmetic answered neither a number nor a boolean"

let operator = function
  | "Add" -> Roc_shaped_ast.Add
  | "Subtract" -> Subtract
  | "Multiply" -> Multiply
  | "Divide" -> Divide
  | "Remainder" -> Remainder
  | "Power" -> Power
  | "StrictEqual" -> Strict_equal
  | "StrictNotEqual" -> Strict_not_equal
  | "Less" -> Less
  | "LessOrEqual" -> Less_or_equal
  | "Greater" -> Greater
  | "GreaterOrEqual" -> Greater_or_equal
  | "BitAnd" -> Bit_and
  | "BitOr" -> Bit_or
  | "BitExclusiveOr" -> Bit_exclusive_or
  | "ShiftLeft" -> Shift_left
  | "ShiftRight" -> Shift_right
  | "ShiftRightUnsigned" -> Shift_right_unsigned
  | other -> failwith ("no operator " ^ other)

(* ---- the copies of BuiltinRules' and Canvas's lambdas (NumberDump.roc's) *)

let floor number =
  if Roc.F64.is_nan number || Roc.F64.is_infinite number || number = 0.0 then number else Roc.F64.div_floor_by number 1.0

let math = function
  | "floor" -> floor
  | "ceil" -> fun x -> -.floor (-.x)
  | "round" ->
    fun x ->
      let floored = floor x in
      if x -. floored >= 0.5 then if x < 0.0 && floored = -1.0 then -0.0 else floored +. 1.0 else floored
  | "trunc" -> fun x -> if Roc.F64.is_nan x || Roc.F64.is_infinite x then x else Roc.F64.div_trunc_by x 1.0
  | "abs" -> Roc.F64.abs
  | "sign" -> fun x -> if x > 0.0 then 1.0 else if x < 0.0 then -1.0 else x
  | "sqrt" -> fun x -> if x < 0.0 then 0.0 /. 0.0 else Roc.F64.sqrt x
  | "sin" -> Roc.F64.sin
  | "cos" -> Roc.F64.cos
  | "tan" -> Roc.F64.tan
  | "fround" -> fun x -> Roc.F32.to_f64 (Roc.F64.to_f32_wrap x)
  | "atan" -> Roc.F64.atan
  | other -> failwith ("no function " ^ other)

let normal_heading degrees = degrees -. (360.0 *. Roc.F64.div_floor_by degrees 360.0)

let direction heading =
  if heading = 0.0 then (0.0, 1.0)
  else if heading = 90.0 then (1.0, 0.0)
  else if heading = 180.0 then (0.0, -1.0)
  else if heading = 270.0 then (-1.0, 0.0)
  else
    let radians = heading *. 3.141592653589793 /. 180.0 in
    (Roc.F64.sin radians, Roc.F64.cos radians)

(* ---- one line's answer, from its name and its arguments *)

let no_cells : Heap.cell Roc.Rlist.t = Roc.Rlist.empty

let answer name args =
  let f i = float_of_arg (List.nth args i) in
  match name with
  | "arithmetic" ->
    let op = List.hd args in
    value_text (Value_rules.arithmetic (operator (String.sub op 3 (String.length op - 3))) (f 1) (f 2))
  | "is_strictly_equal" -> bool_text (Value_rules.is_strictly_equal (Heap.Number (f 0)) (Heap.Number (f 1)))
  | "is_same_value_zero" -> bool_text (Value_rules.is_same_value_zero (Heap.Number (f 0)) (Heap.Number (f 1)))
  | "text_of" -> (
    match Value_rules.text_of no_cells (Heap.Number (f 0)) with
    | Ok said -> "t:" ^ escaped said
    | Error (Inspect.Unsupported why) -> "err:Unsupported " ^ escaped why)
  | "shown_value" -> "t:" ^ escaped (Value_rules.shown_value no_cells (Heap.Number (f 0)))
  | "bit_not" -> number_text (Value_rules.bit_not (f 0))
  | "is_truthy" -> bool_text (Value_rules.is_truthy (Heap.Number (f 0)))
  | "index_of" -> (
    match Value_rules.index_of (Heap.Number (f 0)) with Ok i -> Printf.sprintf "u:%d" i | Error Inspect.Not_index -> "err:NotIndex")
  | "at_index" -> (
    match Value_rules.at_index (Heap.Number (f 0)) (int_of_arg (List.nth args 1)) with
    | Ok i -> Printf.sprintf "u:%d" i
    | Error Value_rules.Out_of_range -> "err:OutOfRange")
  | "relative_index" ->
    Printf.sprintf "u:%d" (Value_rules.relative_index (Heap.Number (f 0)) (int_of_arg (List.nth args 1)) (int_of_arg (List.nth args 2)))
  | "floor_to_i64_try" -> ( match Roc.F64.floor_to_i64_try (f 0) with Ok i -> Printf.sprintf "i:%d" i | Error _ -> "err:OutOfRange")
  | "floor_to_u64_try" -> ( match Roc.F64.floor_to_u64_try (f 0) with Ok i -> Printf.sprintf "u:%d" i | Error _ -> "err:OutOfRange")
  | "to_u64_try" -> ( match Roc.F64.to_u64_try (f 0) with Ok i -> Printf.sprintf "u:%d" i | Error _ -> "err:OutOfRange")
  | "shown_array" ->
    let items = Roc.Rlist.of_list (List.map (fun a -> Heap.Number (float_of_arg a)) args) in
    "t:" ^ escaped (Value_rules.shown_value (Roc.Rlist.of_list [ Heap.Array items ]) (Heap.Reference 0))
  | "power" -> number_text (Value_rules.power (f 0) (f 1))
  | "normal_heading" -> number_text (normal_heading (f 0))
  | "direction" ->
    let sin, cos = direction (f 0) in
    number_text sin ^ "\t" ^ number_text cos
  | name -> number_text (math name (f 0))

(* The line written again from its own name and arguments. *)
let again line =
  match String.split_on_char '\t' line with
  | name :: rest ->
    let rec split_at acc = function
      | "=>" :: _ -> List.rev acc
      | x :: xs -> split_at (x :: acc) xs
      | [] -> failwith "no `=>`"
    in
    let args = split_at [] rest in
    String.concat "\t" ((name :: args) @ [ "=>"; answer name args ])
  | [] -> failwith "an empty line"

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let total = ref 0 and differing = ref [] and by_function = Hashtbl.create 16 and said = ref [] in
    List.iter
      (fun group ->
        let lines = String.split_on_char '\n' (read (Filename.concat folder (group ^ ".txt"))) |> List.filter (( <> ) "") in
        let matched = ref 0 in
        List.iter
          (fun line ->
            incr total;
            let got = try again line with e -> "the run broke: " ^ Printexc.to_string e in
            if got = line then incr matched
            else begin
              let name = List.hd (String.split_on_char '\t' line) in
              Hashtbl.replace by_function name (1 + Option.value ~default:0 (Hashtbl.find_opt by_function name));
              differing := (group, line, got) :: !differing
            end)
          lines;
        said := Printf.sprintf "%s %d of %d" group !matched (List.length lines) :: !said)
      groups;
    let differing = List.rev !differing in
    Printf.printf "numbers: %d of %d match (%s)\n" (!total - List.length differing) !total (String.concat ", " (List.rev !said));
    Hashtbl.fold (fun name n acc -> (name, n) :: acc) by_function []
    |> List.sort compare
    |> List.iter (fun (name, n) -> Printf.printf "  %s: %d differ\n" name n);
    List.iteri (fun i (group, line, got) -> if i < 20 then Printf.printf "  %s:\n    oracle: %s\n    port:   %s\n" group line got) differing;
    if differing <> [] || !total = 0 then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/vm/numbers>\n" Sys.argv.(0);
    exit 2
