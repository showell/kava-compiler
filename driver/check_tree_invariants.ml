(* Hand-written, not generated. Gate 3's tree check, which needs no oracle:
   every input under the folders given (each file whose name ends in `.js`)
   is parsed, and the facts the front end adds for the middle
   (docs/READ.md, "The front-end changes") must hold on its tree.

     check_tree_invariants.exe <folder>...

   The rules, for a text the parser accepts:

   - F2, function numbers: every function in the tree has a number, and
     the numbers are distinct and run 0 to n-1, n the tree's functions.

   It prints one line, `tree invariants: <inputs> inputs (<faults> parse
   faults), <functions> functions hold`, or the first input that breaks a
   rule, with the rule, and exits 1. *)

let read path = In_channel.with_open_bin path In_channel.input_all

exception Broken of string

let broken fmt = Printf.ksprintf (fun why -> raise (Broken why)) fmt

(* Every node of a tree, once each, in written order: [on_expression] on
   each expression, [on_function] on each function's number. *)
type visitor = { on_expression : Ast.expression -> unit; on_function : Ast.function_number -> unit }

let rec expression (v : visitor) (e : Ast.expression) =
  v.on_expression e;
  let each = expression v in
  match e with
  | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ -> ()
  | Template (_, parts, _) -> List.iter each parts
  | Array_lit (elements, _) -> List.iter (element v) elements
  | Object_lit parts -> List.iter (function Ast.Field { value; _ } -> each value | Object_spread (source, _) -> each source) parts
  | Unary (_, operand, _) -> each operand
  | Binary (_, left, right, _) | Logical (_, left, right) | Instance_of (left, right, _, _) -> each left; each right
  | Conditional (test, yes, no) -> each test; each yes; each no
  | Assign (written, _, value, _) -> target v written; each value
  | Update (written, _, _, _) -> target v written
  | Member (receiver, _, _) | Optional_member (receiver, _, _) -> each receiver
  | Index (receiver, key, _) | Optional_index (receiver, key, _) -> each receiver; each key
  | Call (callee, arguments, _) | Optional_call (callee, arguments, _) | New (callee, arguments, _) -> each callee; List.iter (element v) arguments
  | Chain inner -> each inner
  | Function definition -> function_shape v definition
  | Destructure (bound, value, _) -> pattern v bound; each value
  | Instance (_, table) -> each table

and element v (e : Ast.element) = match e with Single inner | Spread (inner, _) -> expression v inner

and target v (t : Ast.target) =
  match t with To_name _ -> () | To_member (receiver, _) -> expression v receiver | To_index (receiver, key) -> expression v receiver; expression v key

and pattern v (p : Ast.pattern) =
  match p with
  | Leaf t -> target v t
  | Array_pattern (items, rest) ->
    List.iter (function Ast.Hole -> () | Item item -> defaulted v item) items;
    Option.iter (pattern v) rest
  | Object_pattern (properties, rest) ->
    List.iter (fun (property : Ast.property_pattern) -> defaulted v property.value) properties;
    Option.iter (pattern v) rest

and defaulted v (d : Ast.defaulted_pattern) = pattern v d.pattern; Option.iter (expression v) d.default

and function_shape : 'name. visitor -> 'name Ast.function_shape -> unit =
 fun v f ->
  (match f.parameters.binding with
   | Plain -> ()
   | Patterned { items; rest } -> List.iter (defaulted v) items; Option.iter (pattern v) rest);
  List.iter (statement v) f.statements;
  v.on_function f.number

and statement v (s : Ast.statement) =
  let each = expression v in
  match s with
  | Expression e | Return e | Throw (e, _) -> each e
  | Declare (_, declarators) -> List.iter (fun (d : Ast.declarator) -> pattern v d.pattern; Option.iter each d.init) declarators
  | Function_declaration { definition; _ } -> function_shape v definition
  | If (test, yes, no) -> each test; statement v yes; statement v no
  | While loop -> each loop.test; statement v loop.body
  | For loop -> statement v loop.init; Option.iter each loop.test; Option.iter each loop.update; statement v loop.body
  | For_of loop -> pattern v loop.pattern; each loop.iterable; statement v loop.body
  | Block_statement b -> block v b
  | Try t ->
    block v t.block;
    Option.iter (fun (handler : Ast.catch_clause) -> Option.iter (pattern v) handler.parameter; block v handler.body) t.handler;
    Option.iter (block v) t.finalizer
  | Switch s -> each s.discriminant; List.iter (fun (c : Ast.case) -> Option.iter each c.test; List.iter (statement v) c.statements) s.cases
  | Labelled (_, inner) -> statement v inner
  | Break _ | Continue _ | Empty -> ()

and block v (b : Ast.block) = List.iter (statement v) b.statements

(* F2: the numbers of [tree]'s functions are distinct and run 0 to n-1.
   Gives n. *)
let check_function_numbers (tree : Ast.program) =
  let numbers = ref [] in
  block { on_expression = (fun _ -> ()); on_function = (fun n -> numbers := n :: !numbers) } tree;
  let sorted = List.sort compare !numbers in
  List.iteri (fun expected n -> if n <> expected then broken "F2: the function numbers, sorted, hold %d where %d belongs (%d functions)" n expected (List.length sorted)) sorted;
  List.length sorted

let () =
  match Array.to_list Sys.argv with
  | _ :: (_ :: _ as folders) ->
    let all = List.concat_map Oracle_compare.inputs folders in
    let inputs, faults, functions =
      List.fold_left
        (fun (inputs, faults, functions) path ->
          match Parser.unresolved_program (read path) with
          | Error _ -> (inputs + 1, faults + 1, functions)
          | Ok tree -> (
            match check_function_numbers tree with
            | held -> (inputs + 1, faults, functions + held)
            | exception Broken why ->
              Printf.printf "tree invariants: %d inputs held; %s breaks one: %s\n" inputs path why;
              exit 1))
        (0, 0, 0) all
    in
    if inputs = 0 then (print_endline "tree invariants: no inputs"; exit 1);
    if functions = 0 then (Printf.printf "tree invariants: %d inputs, no function in any: nothing checked\n" inputs; exit 1);
    Printf.printf "tree invariants: %d inputs (%d parse faults), %d functions hold\n" inputs faults functions
  | _ ->
    prerr_endline "usage: check_tree_invariants.exe <folder>...";
    exit 2
