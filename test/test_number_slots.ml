(* The machine's number slots (vm/machine.ml): numbers the value stack holds
   unboxed. A random walk of pushes, moves, slot copies, number operations
   and reads, held to a model stack of plain Heap.values: every read gives
   the model's value, a number to the bit (-0 and NaN included), and each
   number operation answers as the value rules do (Value_rules.arithmetic,
   is_strictly_equal, index_of), or declines and leaves the stack alone. *)

open Roc

let failures = ref 0
let checks = ref 0

let check what truth =
  incr checks;
  if not truth then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

(* The same value, a number to the bit. *)
let is_same (a : Heap.value) (b : Heap.value) : bool =
  match (a, b) with
  | Heap.Number x, Heap.Number y -> Int64.equal (Int64.bits_of_float x) (Int64.bits_of_float y)
  | Heap.Text x, Heap.Text y -> Text_value.equal x y
  | Heap.Boolean x, Heap.Boolean y -> x = y
  | Heap.Null, Heap.Null | Heap.Undefined, Heap.Undefined -> true
  | Heap.Reference x, Heap.Reference y -> x = y
  | _ -> false

let shown (v : Heap.value) : string =
  match v with
  | Heap.Number n -> Printf.sprintf "Number %h" n
  | Heap.Text t -> "Text " ^ Text_value.to_string t
  | Heap.Boolean b -> Printf.sprintf "Boolean %b" b
  | Heap.Null -> "Null"
  | Heap.Undefined -> "Undefined"
  | Heap.Reference id -> Printf.sprintf "Reference %d" id

let started () : Machine.machine =
  Machine.started ~store:(Heap_store.created ()) ~builtins:Rlist.empty ~main:0 ~schedule:Machine.Doubling
    ~step_limit:1_000_000 ~effect_limit:1_000_000

let numbers =
  [| 0.0; -0.0; Float.nan; 1.0; -1.0; 2.5; 3.0; 1e300; Float.infinity; Float.neg_infinity; 4294967294.0;
     4294967295.0; 9007199254740993.0; 0.1 |]

let operators =
  [| Ast.Add; Ast.Subtract; Ast.Multiply; Ast.Divide; Ast.Remainder; Ast.Power; Ast.Less; Ast.Less_or_equal;
     Ast.Greater; Ast.Greater_or_equal; Ast.Strict_equal; Ast.Strict_not_equal; Ast.Bit_and; Ast.Shift_left |]

let position : Lexer.source_position = { line = 1; column = 1; offset = 0; origin = Lexer.Written }

(* The model's answer for numbers_combined: Some answer when it applies. *)
let combined_answer (operator : Ast.binary_operator) (left : Heap.value) (right : Heap.value) : Heap.value option =
  match (operator, left, right) with
  | (Ast.Strict_equal, Heap.Number _, Heap.Number _) -> Some (Heap.Boolean (Value_rules.is_strictly_equal left right))
  | (Ast.Strict_not_equal, Heap.Number _, Heap.Number _) ->
    Some (Heap.Boolean (not (Value_rules.is_strictly_equal left right)))
  | ((Ast.Add | Ast.Subtract | Ast.Multiply | Ast.Divide | Ast.Less | Ast.Less_or_equal | Ast.Greater
     | Ast.Greater_or_equal), Heap.Number x, Heap.Number y) -> Some (Value_rules.arithmetic operator x y)
  | _ -> None

let () =
  Random.init 2026;
  let machine = started () in
  (* The model stack, its top last. *)
  let model = ref [||] in
  let size () = Array.length !model in
  let get i = !model.(i) in
  let set i v = model := Array.mapi (fun j x -> if j = i then v else x) !model in
  let push v = model := Array.append !model [| v |] in
  let drop n = model := Array.sub !model 0 (size () - n) in
  let random_number () = numbers.(Random.int (Array.length numbers)) in
  for step = 1 to 20000 do
    let n = size () in
    let what = Random.int 16 in
    let name = ref "" in
    (match what with
     | 0 | 1 ->
       name := "pushed_number";
       let x = random_number () in
       ignore (Machine.pushed_number machine x);
       push (Heap.Number x)
     | 2 ->
       name := "pushed";
       let v =
         match Random.int 4 with
         | 0 -> Heap.Number (random_number ())
         | 1 -> Heap.Text (Text_value.of_string (string_of_int (Random.int 5)))
         | 2 -> Heap.Boolean (Random.bool ())
         | _ -> Heap.Undefined
       in
       ignore (Machine.pushed machine v);
       push v
     | 3 when n >= 1 ->
       name := "duplicated";
       ignore (Machine.duplicated machine);
       push (get (n - 1))
     | 4 when n >= 2 ->
       name := "duplicated_pair";
       ignore (Machine.duplicated_pair machine);
       let lower = get (n - 2) and upper = get (n - 1) in
       push lower;
       push upper
     | 5 when n >= 2 ->
       name := "swapped";
       ignore (Machine.swapped machine);
       let lower = get (n - 2) and upper = get (n - 1) in
       set (n - 2) upper;
       set (n - 1) lower
     | 6 when n >= 3 ->
       name := "rotated";
       ignore (Machine.rotated machine);
       let first = get (n - 3) and second = get (n - 2) and third = get (n - 1) in
       set (n - 3) second;
       set (n - 2) third;
       set (n - 1) first
     | 7 when n >= 2 ->
       name := "nipped";
       ignore (Machine.nipped machine);
       let upper = get (n - 1) in
       drop 2;
       push upper
     | 8 when n >= 1 && (n > 30 || Random.bool ()) ->
       name := "dropped";
       let count = 1 + Random.int (min n 3) in
       ignore (Machine.dropped machine count);
       drop count
     | 9 when n >= 1 ->
       name := "slot_pushed";
       let slot = Random.int n in
       ignore (Machine.slot_pushed machine slot);
       push (get slot)
     | 10 when n >= 1 ->
       name := "slot_stored";
       let slot = Random.int n in
       ignore (Machine.slot_stored machine slot);
       set slot (get (n - 1))
     | 11 when n >= 2 ->
       name := "local_set";
       let slot = Random.int (n - 1) in
       ignore (Machine.local_set machine slot);
       set slot (get (n - 1));
       drop 1
     | 12 when n >= 2 ->
       let operator = operators.(Random.int (Array.length operators)) in
       name := "numbers_combined";
       let left = get (n - 2) and right = get (n - 1) in
       let applied = Machine.numbers_combined machine operator in
       (match combined_answer operator left right with
        | Some answer ->
          check (Printf.sprintf "step %d numbers_combined applies" step) applied;
          drop 2;
          push answer
        | None -> check (Printf.sprintf "step %d numbers_combined declines" step) (not applied))
     | 13 when n >= 1 ->
       name := "local_number_stepped";
       let slot = Random.int n in
       let delta = if Random.bool () then 1.0 else -1.0 in
       let fixity = if Random.bool () then Ast.Prefix else Ast.Postfix in
       let applied = Machine.local_number_stepped machine slot { delta; fixity; at = position } in
       (match get slot with
        | Heap.Number old ->
          check (Printf.sprintf "step %d local_number_stepped applies" step) applied;
          set slot (Heap.Number (old +. delta));
          push (Heap.Number (match fixity with Ast.Prefix -> old +. delta | Ast.Postfix -> old))
        | _ -> check (Printf.sprintf "step %d local_number_stepped declines" step) (not applied))
     | 14 when n >= 1 ->
       name := "index_at";
       let depth = 1 + Random.int n in
       let expected = match Value_rules.index_of (get (n - depth)) with Ok p -> p | Error _ -> -1 in
       check (Printf.sprintf "step %d index_at" step) (Machine.index_at machine depth = expected)
     | 15 when n >= 1 ->
       name := "value_at";
       let depth = 1 + Random.int n in
       check (Printf.sprintf "step %d value_at" step) (is_same (Machine.value_at machine depth) (get (n - depth)))
     | _ -> ());
    check (Printf.sprintf "step %d %s top" step !name) (Machine.top machine = size ());
    if step mod 100 = 0 then
      for depth = 1 to size () do
        let got = Machine.value_at machine depth and want = get (size () - depth) in
        if not (is_same got want) then
          check (Printf.sprintf "step %d after %s: depth %d is %s, not %s" step !name depth (shown got) (shown want)) false
      done
  done

let () =
  Printf.printf "number slots: %d of %d checks pass\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
