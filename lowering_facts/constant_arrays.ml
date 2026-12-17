(* Arrays that hold their literal's items for their whole life: the one
   home of that fact, which Range_facts (a for-of's name ranges over the
   items) and Unrolled_loops (a for-of written once per item) read. One
   entry, of_program; one question, items.

   An allow-list, solved over the whole program:

   - a root: a local (not top-level) declared once with an array literal of
     whole number literals, of an i32[] or an i64[], and never written
     again (Local_writes: its declarator is its one write);
   - a parameter p of a top-level function only ever called directly
     (Call_graph.directly_called: never a value, never exported, plain
     parameters, no spread), p an i32[] or an i64[] the function never
     writes;
   - every naming of such a binding, anywhere in the program, by its parent
     node: a for-of's iterable, an item read's receiver (`x[i]`; a store's
     receiver is a target's, never an item read), `x.length`'s receiver
     (a read; `x.length = k` is a target's), or a direct call's plain
     argument whose parameter qualifies. Any other naming (a method's
     receiver such as `x.push`, a store, an alias `let y = x`, a
     return, a field, a spread, an argument of anything else) drops it, and
     so does any naming inside a function nested in another (a capture).
     A call passing x with `inout` or `own` passes the bare name, so its
     parameter's own namings decide: a callee that stores into it drops it.

   Dropping is iterated until nothing more drops (a binding passed to a
   dropped parameter drops; a parameter some call passes anything but a
   qualifying name drops). Then each parameter's items come from the roots
   alone: the items every call passes it, when those are all the same; a
   parameter only its own cycle passes (no root reaches it) has none.
   Every value a qualifying parameter holds is a root's array, unchanged.

   The namings are counted, never keyed by offset: a binding keeps only
   when its namings number exactly those its parents allowed, and no
   naming of it is inside a nested function. So a tree whose Name nodes
   share an offset (a desugaring's) can't hide a naming behind an allowed
   one. *)

open Ast
module B = Program_facts.Binding_table

(* A for-of Constant_arrays answers for (walked): its name and the items
   it takes, in order. *)
type walk = { name : Binding.t; array : Binding.t; items : expression list }

(* The walks by their name's binding alone, no offset: a walk's name is
   written by nothing but its head (Local_writes counts that one write), so
   a name binding belongs to one for-of. walked checks the array too. *)
type t = { items : expression list B.t; walks : walk B.t }

(* Whether [binding] is an i32[] or an i64[]. *)
let is_integer_array facts binding : bool =
  match Program_facts.binding_kind facts binding with Some (Value_kind.Array (Kava_types.Whole _)) -> true | _ -> false

let is_whole_literal (e : expression) : bool = match e with Number (f, _, _) -> Float.is_integer f | _ -> false

(* A root's items: its declarator's array literal, every item a whole
   literal. *)
let literal_items (init : expression option) =
  match init with
  | Some (Array_lit (elements, _)) ->
      let items = List.filter_map (function Single e when is_whole_literal e -> Some e | _ -> None) elements in
      if List.length items = List.length elements then Some items else None
  | _ -> None

(* Each local binding named inside a function nested in another (a
   top-level function's body is no nesting): a capture's namings, given to
   [captured]. *)
let captures (facts : Program_facts.t) (captured : Binding.t -> unit) statements =
  let mark (body : statement list) =
    Tree_nodes.iter (function Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) -> captured binding | _ -> ()) body
  in
  Tree_nodes.iter
    (function
      | Tree_nodes.An_expression (Function g) -> mark g.statements
      | Tree_nodes.A_statement (Function_declaration { definition; slot = Local { binding; _ } }) when not (B.mem facts.functions binding) -> mark definition.statements
      | Tree_nodes.A_statement (Function_declaration { definition; slot = Global _ | Undeclared | Unresolved }) -> mark definition.statements
      | _ -> ())
    statements

let of_program (facts : Program_facts.t) (graph : Call_graph.t) (statements : statement list) : t =
  (* The candidates: roots with their items, parameters by (function, i). *)
  let roots = B.create 16 and writes = B.create 64 in
  Local_writes.iter (fun b _ -> B.replace writes b (1 + Option.value ~default:0 (B.find_opt writes b))) statements;
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Declare (_, declarators)) ->
          List.iter
            (fun (d : declarator) ->
              match d.pattern, literal_items d.init with
              | Leaf (To_name (_, Local { binding; _ }, _)), Some items
                when is_integer_array facts binding && (not (B.mem facts.top_level binding)) && B.find_opt writes binding = Some 1 ->
                  B.replace roots binding items
              | _ -> ())
            declarators
      | _ -> ())
    statements;
  let parameters = B.create 16 in  (* a parameter's binding: its function's binding and its place *)
  B.iter
    (fun f_binding (_, (f : Program_facts.top_function)) ->
      match Call_graph.directly_called graph f_binding with
      | Some direct ->
          List.iteri
            (fun i _ ->
              let p = Binding.nth f.definition.base i in
              if (not direct.written.(i)) && is_integer_array facts p then B.replace parameters p (f_binding, i))
            f.definition.parameters.names
      | None -> ())
    facts.functions;
  let is_candidate b : bool = B.mem roots b || B.mem parameters b in
  (* Every naming of a candidate, counted: by its parent when the parent
     allows it, and as a Name; and the passes, a candidate given to a
     parameter. *)
  let allowed = B.create 16 and namings = B.create 16 and passes = ref [] in
  let candidate_name (e : expression) = match e with Name (_, Local { binding; _ }, _) when is_candidate binding -> Some binding | _ -> None in
  (* Each allow is given the very child Tree_nodes pushes for that parent
     (a for-of's iterable, an Index's or a Member's receiver, a call's
     Single argument), so each allowed naming is also met once as a Name
     and the two counts agree. An allow given a grandchild would count a
     naming Tree_nodes meets under another parent, and the equality would
     no longer mean "every naming allowed". *)
  let allow (e : expression) = Option.iter (Program_facts.count_one allowed) (candidate_name e) in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (For_of { iterable; _ }) -> allow iterable
      | Tree_nodes.An_expression (Index { receiver; _ }) -> allow receiver
      | Tree_nodes.An_expression (Member { receiver; key = "length"; _ }) -> allow receiver
      | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding = g; _ }, _); arguments; _ }) when Call_graph.directly_called graph g <> None ->
          List.iteri
            (fun i (argument : element) ->
              match argument with
              | Single a -> (
                  match candidate_name a with
                  | Some b -> Program_facts.count_one allowed b; passes := (b, g, i) :: !passes
                  | None -> ())
              | Spread _ -> ())
            arguments
      | Tree_nodes.An_expression e -> Option.iter (Program_facts.count_one namings) (candidate_name e)
      | _ -> ())
    statements;
  let dropped = B.create 16 in
  B.iter (fun b count -> if B.find_opt allowed b <> Some count then B.replace dropped b ()) namings;
  captures facts (fun b -> if is_candidate b then B.replace dropped b ()) statements;
  (* A parameter some call passes anything but a candidate's name drops. *)
  B.iter
    (fun p (g, i) ->
      match Call_graph.directly_called graph g with
      | Some direct ->
          List.iter
            (fun arguments ->
              match List.nth_opt arguments i with
              | Some a when candidate_name a <> None -> ()
              | _ -> B.replace dropped p ())
            direct.arguments
      | None -> B.replace dropped p ())
    parameters;
  let nth_parameter g i =
    let found = ref None in
    B.iter (fun p (g', i') -> if Binding.compare g g' = 0 && i = i' then found := Some p) parameters;
    !found
  in
  (* Drop until nothing more drops: a candidate passed to a dropped
     parameter, and a parameter passed a dropped candidate. *)
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (b, g, i) ->
        match nth_parameter g i with
        | Some p ->
            if B.mem dropped p && not (B.mem dropped b) then (B.replace dropped b (); changed := true);
            if B.mem dropped b && not (B.mem dropped p) then (B.replace dropped p (); changed := true)
        | None -> if not (B.mem dropped b) then (B.replace dropped b (); changed := true))
      !passes
  done;
  (* The items: the roots', then each parameter's from what reaches it from
     a root, the same items from every call, or none. *)
  let items = B.create 16 in
  B.iter (fun b list -> if not (B.mem dropped b) then B.replace items b list) roots;
  let conflicted = B.create 8 in
  let same (a : expression list) (b : expression list) : bool =
    List.length a = List.length b && List.for_all2 (fun (x : expression) (y : expression) -> match x, y with Number (m, _, _), Number (n, _, _) -> m = n | _ -> false) a b
  in
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (b, g, i) ->
        match nth_parameter g i, B.find_opt items b with
        | Some p, Some given when not (B.mem dropped p || B.mem conflicted p) -> (
            match B.find_opt items p with
            | None -> B.replace items p given; changed := true
            | Some had when same had given -> ()
            | Some _ -> B.remove items p; B.replace conflicted p (); changed := true)
        | _ -> ())
      !passes
  done;
  (* A parameter whose items came from a root but which some call passes a
     binding with none (a cycle-only one, or a conflicted one) has none. *)
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (b, g, i) ->
        match nth_parameter g i with
        | Some p when B.mem items p && not (B.mem items b) -> B.remove items p; changed := true
        | _ -> ())
      !passes
  done;
  (* Each for-of over such an array whose name nothing but its head writes
     (its one write, Bound). *)
  let walks = B.create 8 in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (For_of { pattern = Leaf (To_name (_, Local { binding = name; _ }, _)); iterable = Name (_, Local { binding = a; _ }, _); _ })
        when B.find_opt writes name = Some 1 -> (
          match B.find_opt items a with Some list -> B.replace walks name { name; array = a; items = list } | None -> ())
      | _ -> ())
    statements;
  { items; walks }

(* The whole literals [binding] holds for its whole life, in order, or
   None. *)
let items t binding = B.find_opt t.items binding

(* The one question about a for-of: for (const x of a), x written by
   nothing but its head and a an array this module knows, its name and a's
   items; None for any other for-of. Range_facts (x's range) and
   Unrolled_loops (x read as each item) both ask it. *)
let walked t (s : statement) =
  match s with
  | For_of { pattern = Leaf (To_name (_, Local { binding = name; _ }, _)); iterable = Name (_, Local { binding = a; _ }, _); _ } -> (
      match B.find_opt t.walks name with
      | Some walk when Binding.compare walk.array a = 0 -> Some walk
      | Some _ | None -> None)
  | _ -> None
