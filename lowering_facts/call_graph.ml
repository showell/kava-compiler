open Ast
module B = Program_facts.Binding_table

type direct = { arguments : expression list list; written : bool array }

type t = {
  names : string array;
  calls : int list array;
  callees : int list array;
  component : int array;
  recursive_by_unit : bool array;
  callee_first : int array;
  units : int B.t;
  direct : direct B.t;
}

let start_unit = 0

let top_level_calls (facts : Program_facts.t) units statements =
  let calls = ref [] in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding; _ }, _); _ }) when B.mem facts.functions binding ->
          calls := B.find units binding :: !calls
      | _ -> ())
    statements;
  List.rev !calls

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

let direct_functions (facts : Program_facts.t) (program : program) =
  let named = B.create 16 and called = B.create 16 and calls = B.create 16 in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) when B.mem facts.functions binding -> Program_facts.count_one named binding
      | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding; _ }, _); arguments; _ }) when B.mem facts.functions binding -> let arguments = Ast.argument_elements arguments in
          Program_facts.count_one called binding;
          B.replace calls binding (arguments :: Option.value ~default:[] (B.find_opt calls binding))
      | _ -> ())
    program.statements;
  let direct = B.create 16 in
  B.iter
    (fun binding (_, (f : Program_facts.top_function)) ->
      let d = f.definition in
      let count = List.length (Ast.parameter_bindings d.parameters) in
      let calls = List.rev (Option.value ~default:[] (B.find_opt calls binding)) in
      let singles (arguments : element list) = List.filter_map (function Single e -> Some e | Spread _ -> None) arguments in
      let is_direct : bool =
        B.find_opt named binding = B.find_opt called binding
        && (not (List.mem d.name facts.exports))
        && (Ast.parameter_binding d.parameters) = Plain
        && List.for_all (fun (arguments : element list) -> List.length (singles arguments) = count && List.length arguments = count) calls
      in
      if is_direct then begin
        let written = Array.make count false in
        let names = Ast.parameter_bindings d.parameters in
        Local_writes.iter
          (fun b _ -> List.iteri (fun i _ -> if Binding.compare b (Binding.nth d.base i) = 0 then written.(i) <- true) names)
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

let directly_called t binding = B.find_opt t.direct binding
let name t u = t.names.(u)
