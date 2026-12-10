(* The module report: a module's function count, its line count, and the
   strongly connected components of its call graph, callees first. A
   component of more than one function is mutual recursion, which OCaml
   writes as one `let rec ... and ...`. *)

open Syntax

(* Every name an expression reads, at any depth. *)
let rec names_read (e : expression) =
  let all = List.concat_map names_read in
  match e.shape with
  | Variable name -> [ name ]
  | Integer _ | Fraction _ | Character _ | Tag _ | Unread _ -> []
  | String_literal parts -> List.concat_map (function Text _ -> [] | Interpolation e -> names_read e) parts
  | Call { callee; arguments } -> all (callee :: arguments)
  | Method_call { receiver; arguments; _ } -> all (receiver :: arguments)
  | Field_access { record; _ } -> names_read record
  | Binary { left; right; _ } -> all [ left; right ]
  | Not e | Negate e | Parenthesized e | Try_or_return e | Return_expression e | Crash e -> names_read e
  | If { condition; then_branch; else_branch } -> all (condition :: then_branch :: Option.to_list else_branch)
  | Match { scrutinee; branches } -> all (scrutinee :: List.concat_map (fun b -> Option.to_list b.guard @ [ b.body ]) branches)
  | Lambda { body; _ } -> names_read body
  | Block statements -> List.concat_map statement_names_read statements
  | Record { base; fields } -> all (Option.to_list base @ List.map (fun f -> f.value) fields)
  | List_literal items | Tuple items -> all items

and statement_names_read (s : statement) =
  match s.shape with
  | Let { bound = e; _ } | Var { initial = e; _ } | Assign { assigned = e; _ } | Return e | Expression_statement e ->
    names_read e
  | While { condition; body } -> names_read condition @ names_read body
  | For { items; body; _ } -> names_read items @ names_read body
  | Annotation _ | Unread_statement _ -> []

(* The definition a name reads, when it is the module's own: `M.f` is `f`,
   and `M.Expression.is_eq` is the nominal type's `Expression.is_eq`. *)
let own_name module_name (n : name) =
  let prefix = module_name ^ "." in
  let k = String.length prefix in
  match n.qualifier with
  | Some q when q = module_name -> Some n.base
  | Some q when String.length q > k && String.sub q 0 k = prefix -> Some (String.sub q k (String.length q - k) ^ "." ^ n.base)
  | _ -> None

(* The module's own definitions each definition calls. *)
let call_graph (m : roc_module) =
  let own = List.map (fun d -> d.definition_name) m.definitions in
  let calls d =
    names_read d.definition_value
    |> List.filter_map (fun n ->
           match own_name m.module_name n with Some d when List.mem d own -> Some d | _ -> None)
    |> List.sort_uniq compare
  in
  List.map (fun d -> (d.definition_name, calls d)) m.definitions

(* Tarjan's algorithm; it finishes a component only after every component
   it reaches, so the list comes out callees first. *)
let components graph =
  let index = Hashtbl.create 64 and low = Hashtbl.create 64 and on_stack = Hashtbl.create 64 in
  let stack = ref [] and next = ref 0 and found = ref [] in
  let rec visit v =
    Hashtbl.replace index v !next;
    Hashtbl.replace low v !next;
    incr next;
    stack := v :: !stack;
    Hashtbl.replace on_stack v true;
    List.iter
      (fun w ->
        if not (Hashtbl.mem index w) then begin
          visit w;
          Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find low w))
        end
        else if Hashtbl.mem on_stack w then Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find index w)))
      (List.assoc v graph);
    if Hashtbl.find low v = Hashtbl.find index v then begin
      let rec pop component =
        match !stack with
        | w :: rest ->
          stack := rest;
          Hashtbl.remove on_stack w;
          if w = v then w :: component else pop (w :: component)
        | [] -> component
      in
      found := pop [] :: !found
    end
  in
  List.iter (fun (v, _) -> if not (Hashtbl.mem index v) then visit v) graph;
  List.rev !found

let print ~file_name ~line_count (m : roc_module) =
  let functions = List.filter (fun d -> match d.definition_value.shape with Lambda _ -> true | _ -> false) m.definitions in
  let graph = call_graph m in
  let parts = components graph in
  Printf.printf "module %s (%s): %d lines, %d functions, %d other definitions, %d type declarations\n" m.module_name
    file_name line_count (List.length functions)
    (List.length m.definitions - List.length functions)
    (List.length m.type_declarations);
  if m.expects > 0 then
    Printf.printf "top-level expects: %d, not translated (tests, not the module's code: milestone 4)\n" m.expects;
  Printf.printf "call graph: %d strongly connected components, callees first:\n" (List.length parts);
  List.iter
    (fun component ->
      match component with
      | [ single ] ->
        let self = List.mem single (List.assoc single graph) in
        Printf.printf "  %s%s\n" single (if self then "  (calls itself)" else "")
      | many -> Printf.printf "  { %s }  (mutually recursive)\n" (String.concat ", " many))
    parts
