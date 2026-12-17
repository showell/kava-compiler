(* The program's call graph, a prepared input of the lowering's
   optimizations (Inlining reads it): each unit, `_start` (unit 0) then
   each top-level function in written order (unit 1 + its order), with the
   top-level functions it calls, every call in the order Tree_nodes meets
   it; and Tarjan's strongly connected components over it, numbered callee
   first, so a unit's callees outside its own component are numbered below
   it; and which functions are only ever called directly
   (directly_called). One entry, of_program.

   Pass_reset numbers its SCCs over Escapes.callees, whose order is the
   evaluation order's; this graph's order is Tree_nodes', so the two
   numberings of unrelated components may differ, and Pass_reset stays on
   its own until that order is the same here. *)

open Ast
module B = Program_facts.Binding_table

(* A top-level function only called directly (directly_called): each call's
   arguments, every one a Single, as many as its parameters; and each
   parameter, whether anything writes it (Local_writes, nested functions
   included). *)
type direct = { arguments : expression list list; written : bool array }

type t = {
  names : string array;  (* each unit's name, `_start` first *)
  calls : int list array;  (* each unit's calls of top-level functions, every call, in Tree_nodes' order *)
  callees : int list array;  (* the same, each callee once, in the order first met *)
  component : int array;  (* each unit's SCC, numbered callee first *)
  recursive_by_unit : bool array;  (* each unit: in an SCC of two or more units, or calling itself *)
  callee_first : int array;  (* the units, their components' numbers ascending (Tarjan's pop order) *)
  units : int B.t;  (* a top-level function's unit, by its binding *)
  direct : direct B.t;  (* each top-level function only called directly, by its binding *)
}

let start_unit = 0

(* The calls of top-level functions in [statements], every one. *)
let top_level_calls (facts : Program_facts.t) units statements =
  let calls = ref [] in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding; _ }, _); _ }) when B.mem facts.functions binding ->
          calls := B.find units binding :: !calls
      | _ -> ())
    statements;
  List.rev !calls

(* Tarjan's SCCs without recursion: each unit's component, callee first,
   and the units in pop order. *)
let components (callees : int list array) =
  let count = Array.length callees in
  let index = Array.make count (-1) and low = Array.make count 0 and on_stack = Array.make count false in
  let component = Array.make count (-1) and order = ref [] in
  let stack = ref [] and next = ref 0 and components = ref 0 in
  let enter v =
    index.(v) <- !next; low.(v) <- !next; incr next;
    stack := v :: !stack; on_stack.(v) <- true
  in
  let visit root =
    enter root;
    let frames = ref [ (root, ref callees.(root)) ] in
    while !frames <> [] do
      match !frames with
      | [] -> ()
      | (v, rest) :: outer -> (
          match !rest with
          | x :: more ->
              rest := more;
              if index.(x) < 0 then begin enter x; frames := (x, ref callees.(x)) :: !frames end
              else if on_stack.(x) then low.(v) <- min low.(v) index.(x)
          | [] ->
              frames := outer;
              (match outer with (u, _) :: _ -> low.(u) <- min low.(u) low.(v) | [] -> ());
              if low.(v) = index.(v) then begin
                let c = !components in
                incr components;
                let rec pop () =
                  match !stack with
                  | x :: below ->
                      stack := below; on_stack.(x) <- false;
                      component.(x) <- c; order := x :: !order;
                      if x <> v then pop ()
                  | [] -> ()
                in
                pop ()
              end)
    done
  in
  for v = 0 to count - 1 do if index.(v) < 0 then visit v done;
  (component, Array.of_list (List.rev !order))

(* The one home of "a function only ever called directly by name": a
   top-level function whose every naming is a call's callee (never a
   value, an optional call's callee or a method's receiver), not exported
   (a page's call passes what it likes), with plain parameters (no rest,
   no pattern; a default is refused by kava, LANGUAGE.md's "Exactly N
   parameters", and a call of a function value by its value-call rules),
   each of its calls passing exactly one Single argument a parameter (no
   spread). Its parameters' values are then exactly its calls' arguments:
   Range_facts and Constant_arrays read them so. *)
let direct_functions (facts : Program_facts.t) (program : program) =
  (* Each function's namings and its namings as a callee, counted, never
     keyed by offset: a tree whose Name nodes share an offset (a
     desugaring's) can't hide a value naming behind a callee. *)
  let named = B.create 16 and called = B.create 16 and calls = B.create 16 in
  let counted table binding = B.replace table binding (1 + Option.value ~default:0 (B.find_opt table binding)) in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) when B.mem facts.functions binding -> counted named binding
      | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding; _ }, _); arguments; _ }) when B.mem facts.functions binding ->
          counted called binding;
          B.replace calls binding (arguments :: Option.value ~default:[] (B.find_opt calls binding))
      | _ -> ())
    program.statements;
  let direct = B.create 16 in
  B.iter
    (fun binding (_, (f : Program_facts.top_function)) ->
      let d = f.definition in
      let count = List.length d.parameters.names in
      let calls = List.rev (Option.value ~default:[] (B.find_opt calls binding)) in
      let singles (arguments : element list) = List.filter_map (function Single e -> Some e | Spread _ -> None) arguments in
      let is_direct : bool =
        B.find_opt named binding = B.find_opt called binding
        && (not (List.mem d.name facts.exports))
        && d.parameters.binding = Plain
        && List.for_all (fun (arguments : element list) -> List.length (singles arguments) = count && List.length arguments = count) calls
      in
      if is_direct then begin
        let written = Array.make count false in
        Local_writes.iter
          (fun b _ -> List.iteri (fun i _ -> if Binding.compare b (Binding.nth d.base i) = 0 then written.(i) <- true) d.parameters.names)
          d.statements;
        B.replace direct binding { arguments = Long_lists.map singles calls; written }
      end)
    facts.functions;
  direct

let of_program (facts : Program_facts.t) (program : program) : t =
  let units = B.create 16 in
  B.iter (fun binding (order, _) -> B.replace units binding (1 + order)) facts.functions;
  let names = Array.of_list ("_start" :: Long_lists.map (fun (f : Program_facts.top_function) -> f.definition.name) facts.function_order) in
  let bodies = program.statements :: Long_lists.map (fun (f : Program_facts.top_function) -> f.definition.statements) facts.function_order in
  let calls = Array.of_list (Long_lists.map (top_level_calls facts units) bodies) in
  let callees =
    Array.map
      (fun called ->
        let seen = Hashtbl.create 8 in
        List.filter (fun c -> if Hashtbl.mem seen c then false else (Hashtbl.replace seen c (); true)) called)
      calls
  in
  let component, callee_first = components callees in
  let size = Array.make (Array.length names) 0 in
  Array.iter (fun c -> size.(c) <- size.(c) + 1) component;
  let recursive_by_unit = Array.mapi (fun u c -> size.(c) > 1 || List.mem u callees.(u)) component in
  { names; calls; callees; component; recursive_by_unit; callee_first; units; direct = direct_functions facts program }

let unit_of_binding t binding = B.find_opt t.units binding

(* [binding]'s calls and its parameters' writes when it is a top-level
   function only called directly (direct_functions' rule), else None. *)
let directly_called t binding = B.find_opt t.direct binding
let name t u = t.names.(u)
