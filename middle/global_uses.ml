(* Global uses: what each top-level function names and writes of the
   program's top-level variables, the one home of the fact (Steve,
   2026-12-17: the middle holds what the program says; each backend decides
   for itself). Made once per program, from the tree before the ownership
   walk (Kava_program.owned), and read by ownership's global-loan rule
   (Ownership_global_loans), wasm's escapes and both backends' choice of the
   variables kept where every function reaches them (wasm's globals, x86's
   .bss words), each asking it directly.

   It reads the tree the ownership rules judge, before Kava_program drops
   the top-level `expect` statements to make the compilers' tree (whose
   bindings are the same). The two agree on what this finds only because
   an expect may not call sort: an expect holds no function declaration,
   and a comparator written at a sort inside one would be walked here but
   lifted from no backend's tree. If that rule goes, this must read the
   compilers' tree.

   A top-level variable is a binding of the program's scope that no
   top-level function declaration declares ([top_level_variables], the
   rule's one home, which Program_facts reads too). A top-level function's body,
   the functions written inside it included (Tree_nodes walks them), names
   one when it

   - reads it (a Name), or
   - gives it a new value: any of Local_writes' forms (an assignment of any
     operator, a step, a pattern's name).

   A change in place (a store into a part at any depth, a changing method,
   an `inout` or `own` argument) is Ownership_freeze.changes' answer,
   which needs the ownership rules' own facts: the global-loan rule asks it
   of each variable a function names here, and follows the calls itself.

   The top-level function declarations are walked, and each comparator
   written at a sort in the top-level code (Sort_comparators), which every
   backend's tree makes a top-level function of its own
   (Comparators.lifted). Any other function written at the top level as a
   value (an arrow, a callback) names variables this misses, and that is
   sound today only because every backend refuses such a function
   (closures come later, the x23 review's F6); when one compiles, its body
   belongs here. *)

open Ast

(* One function's uses, each variable by its binding's id. *)
type uses = {
  reads : (int, unit) Hashtbl.t;
  new_values : (int, unit) Hashtbl.t;
  names : Binding.t list;  (* read or given a new value, newest first *)
}

type t = {
  by_function : (int, uses) Hashtbl.t;  (* a top-level function's uses, by its binding's id *)
  named : Binding.t list;  (* every variable some function names, in the order first met *)
  named_ids : (int, unit) Hashtbl.t;  (* [named], by binding id *)
  given_new_values : (int, unit) Hashtbl.t;  (* every variable some function gives a new value *)
}

let id binding = Binding.to_int binding

let top_level_variables (program : program) : Binding.t list =
  let declared_functions = Hashtbl.create 16 in
  List.iter
    (fun (statement : statement) ->
      match statement with
      | Function_declaration { slot = Local { binding; _ }; _ } -> Hashtbl.replace declared_functions (id binding) ()
      | _ -> ())
    program.statements;
  let found = ref [] in
  (match program.scope with
   | Some { names; base } ->
       List.iteri (fun i _ -> let b = Binding.nth base i in if not (Hashtbl.mem declared_functions (id b)) then found := b :: !found) names
   | None -> ());
  List.rev !found

let of_program (program : program) : t =
  let top_level = Hashtbl.create 16 in
  List.iter (fun b -> Hashtbl.replace top_level (id b) ()) (top_level_variables program);
  let functions =
    List.filter_map
      (fun (statement : statement) ->
        match statement with
        | Function_declaration { definition; slot = Local { binding; _ } } -> Some (binding, definition)
        | _ -> None)
      program.statements
  in
  let t = { by_function = Hashtbl.create 16; named = []; named_ids = Hashtbl.create 16; given_new_values = Hashtbl.create 8 } in
  let named = ref [] in
  let walked statements =
    let uses = { reads = Hashtbl.create 8; new_values = Hashtbl.create 4; names = [] } in
    let names = ref [] in
    let noted table binding =
      if Hashtbl.mem top_level (id binding) then begin
        if not (Hashtbl.mem uses.reads (id binding) || Hashtbl.mem uses.new_values (id binding)) then names := binding :: !names;
        Hashtbl.replace table (id binding) ();
        if not (Hashtbl.mem t.named_ids (id binding)) then begin
          Hashtbl.replace t.named_ids (id binding) ();
          named := binding :: !named
        end
      end
    in
    Local_writes.iter
      ~each:(function Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) -> noted uses.reads binding | _ -> ())
      (fun binding _ ->
        noted uses.new_values binding;
        if Hashtbl.mem top_level (id binding) then Hashtbl.replace t.given_new_values (id binding) ())
      statements;
    { uses with names = !names }
  in
  List.iter (fun (f, (definition : declared_function)) -> Hashtbl.replace t.by_function (id f) (walked definition.statements)) functions;
  (* Each sort comparator written in the top-level code: each backend's
     tree makes it a top-level function (Sort_comparators), so what it
     names is a function's too; it has no binding of the program's. *)
  Sort_comparators.iter_top_level (fun f -> ignore (walked f.statements)) program.statements;
  { t with named = List.rev !named }

let named t = t.named
let is_named t binding : bool = Hashtbl.mem t.named_ids (id binding)
let is_given_new_value t binding : bool = Hashtbl.mem t.given_new_values (id binding)

let function_uses t ~function_binding = Hashtbl.find_opt t.by_function (id function_binding)

let function_names t ~function_binding : Binding.t list = match function_uses t ~function_binding with Some u -> List.rev u.names | None -> []

let function_reads t ~function_binding binding : bool =
  match function_uses t ~function_binding with Some u -> Hashtbl.mem u.reads (id binding) | None -> false

let function_gives_new_value t ~function_binding binding : bool =
  match function_uses t ~function_binding with Some u -> Hashtbl.mem u.new_values (id binding) | None -> false
