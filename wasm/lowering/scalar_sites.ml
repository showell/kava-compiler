open Ast

module B = Program_facts.Binding_table

module Physical = Hashtbl.Make (struct
  type t = Ast.expression
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type source = From_site of expression | From_name of Binding.t | From_other

type literal = { owner : string; mutable bound : int; mutable is_elsewhere : bool; in_loop : bool }

type walk = {
  facts : Program_facts.t;
  mutable owner : string;
  mutable depth : int;
  mutable nested : int;
  sources : source list B.t;
  refused : unit B.t;
  keys_used : (string, unit) Hashtbl.t B.t;
  seen : unit B.t;
  mutable order : Binding.t list;
  literals : literal Physical.t;
  mutable literal_order : expression list;
  field_values : (string * expression option) list B.t;
}

let is_object (facts : Program_facts.t) binding : bool =
  match Program_facts.binding_kind facts binding with Some (Value_kind.Object _) -> true | _ -> false

let noted w b = if not (B.mem w.seen b) then begin B.replace w.seen b (); w.order <- b :: w.order end
let refused_if_nested w b = if w.nested > 0 then B.replace w.refused b ()
let add_source w b s = noted w b; refused_if_nested w b; B.replace w.sources b (s :: Option.value ~default:[] (B.find_opt w.sources b))
let refuse w b = noted w b; B.replace w.refused b ()
let key_used w b k =
  noted w b;
  refused_if_nested w b;
  match B.find_opt w.keys_used b with
  | Some keys -> Hashtbl.replace keys k ()
  | None -> let keys = Hashtbl.create 4 in Hashtbl.replace keys k (); B.replace w.keys_used b keys

let literal_met w (e : expression) ~(is_bound : bool) =
  let l =
    match Physical.find_opt w.literals e with
    | Some l -> l
    | None ->
        let l = { owner = w.owner; bound = 0; is_elsewhere = false; in_loop = w.depth > 0 } in
        Physical.replace w.literals e l;
        w.literal_order <- e :: w.literal_order;
        l
  in
  if is_bound && w.nested = 0 then l.bound <- l.bound + 1 else l.is_elsewhere <- true

let children (e : expression) : expression list =
  let elements items = Long_lists.map (function Single x | Spread (x, _) -> x) items in
  match e with
  | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ | Function _ -> []
  | Template (_, xs, _) -> xs
  | Array_lit (items, _) -> elements items
  | Object_lit (parts, _) -> Long_lists.map (function Field { value; _ } -> value | Object_spread (x, _) -> x) parts
  | Unary { operand; _ } -> [ operand ]
  | Binary { left; right; _ } | Logical (_, left, right) -> [ left; right ]
  | Conditional (a, b, c) -> [ a; b; c ]
  | Member { receiver; _ } | Optional_member { receiver; _ } -> [ receiver ]
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> [ receiver; key ]
  | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } -> callee :: elements arguments
  | Chain x | Instance (_, x) -> [ x ]
  | New (callee, items, _) -> callee :: elements items
  | Instance_of (a, b, _, _) -> [ a; b ]
  | Written _ -> .

let write_children (wr : write) : expression list =
  match wr with
  | Assign { target; value; _ } -> (
      match target with
      | To_name _ -> [ value ]
      | To_member (receiver, _) -> [ receiver; value ]
      | To_index { receiver; key; _ } -> [ receiver; key; value ])
  | Update { target; _ } -> (
      match target with To_name _ -> [] | To_member (receiver, _) -> [ receiver ] | To_index { receiver; key; _ } -> [ receiver; key ])
  | Destructure (_, x, _) -> [ x ]

let object_local w (e : expression) =
  match e with Name (_, Local { binding; _ }, _) when is_object w.facts binding -> Some binding | _ -> None

let rec expression w (e : expression) =
  match e with
  | Name (_, Local { binding; _ }, _) -> if is_object w.facts binding then refuse w binding
  | Object_lit _ -> literal_met w e ~is_bound:false; List.iter (expression w) (children e)
  | Member { receiver; key; _ } -> received w receiver key
  | Function f -> nested_walk w f.statements
  | _ -> List.iter (expression w) (children e)

and written w (wr : write) =
  match wr with
  | Assign { target = To_member (receiver, key); value; operator; _ } ->
      (match receiver with
       | Name (_, Local { binding; _ }, _) ->
           let given = match operator with Set -> Some value | Combine _ | Logically _ -> None in
           B.replace w.field_values binding ((key, given) :: Option.value ~default:[] (B.find_opt w.field_values binding))
       | _ -> ());
      received w receiver key;
      expression w value
  | Update { target = To_member (receiver, key); _ } -> received w receiver key
  | Assign { target = To_name (_, Local { binding; _ }, _); value; _ } ->
      if is_object w.facts binding then add_source w binding From_other;
      expression w value
  | _ -> List.iter (expression w) (write_children wr)

and received w receiver key =
  match object_local w receiver with Some b -> key_used w b key | None -> expression w receiver

and bound w b (v : expression) =
  match v with
  | Object_lit _ -> add_source w b (From_site v); literal_met w v ~is_bound:true; List.iter (expression w) (children v)
  | Name (_, Local { binding = c; _ }, _) when is_object w.facts c -> add_source w b (From_name c); noted w c
  | _ -> add_source w b From_other; expression w v

and statement w (s : statement) =
  let looped walk = w.depth <- w.depth + 1; walk (); w.depth <- w.depth - 1 in
  match s with
  | Effect (Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ }) when is_object w.facts binding ->
      bound w binding value
  | Effect wr -> written w wr
  | Expression e -> expression w e
  | Declare (_, declarators) ->
      List.iter
        (fun (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, _)), Some init when is_object w.facts binding -> bound w binding init
          | Leaf (To_name (_, Local { binding; _ }, _)), None when is_object w.facts binding -> add_source w binding From_other
          | _, Some init -> expression w init
          | _, None -> ())
        declarators
  | Function_declaration { definition; _ } -> nested_walk w definition.statements
  | Break _ | Continue _ | Empty -> ()
  | If (test, yes, no) -> expression w test; statement w yes; statement w no
  | While { test; body; _ } -> looped (fun () -> expression w test; statement w body)
  | For { init; test; update; body; _ } ->
      statement w init;
      looped (fun () -> Option.iter (expression w) test; Option.iter (fun (u : loop_update) -> statement w (match u with Stepped_by wr -> Effect wr | Evaluated e -> Expression e)) update; statement w body)
  | For_of { pattern; iterable; body; _ } ->
      expression w iterable;
      (match pattern with
       | Leaf (To_name (_, Local { binding; _ }, _)) when is_object w.facts binding -> add_source w binding From_other
       | _ -> ());
      looped (fun () -> statement w body)
  | Block_statement { statements; _ } -> List.iter (statement w) statements
  | Return e | Throw (e, _) -> expression w e
  | Try { block; handler; finalizer } ->
      List.iter (statement w) block.statements;
      Option.iter (fun (c : catch_clause) -> List.iter (statement w) c.body.statements) handler;
      Option.iter (fun (b : block) -> List.iter (statement w) b.statements) finalizer
  | Switch { discriminant; cases; _ } ->
      expression w discriminant;
      List.iter (fun (c : case) -> Option.iter (expression w) c.test; List.iter (statement w) c.statements) cases
  | Labelled (_, inner) -> statement w inner

and nested_walk w statements =
  w.nested <- w.nested + 1;
  List.iter (statement w) statements;
  w.nested <- w.nested - 1

type t = {
  replaced : unit Physical.t;
  replaced_sites : (int, unit) Hashtbl.t;
  of_binding : int B.t;
  decided : (string * string list) list;
}

let literal_keys (e : expression) =
  match e with
  | Object_lit (parts, _) ->
      if List.exists (function Object_spread _ -> true | Field _ -> false) parts then None
      else Some (List.filter_map (function Field { key; _ } -> Some key | Object_spread _ -> None) parts)
  | _ -> None

let rec names_any group (e : expression) : bool =
  match e with
  | Name (_, Local { binding; _ }, _) -> B.mem group binding
  | _ -> List.exists (names_any group) (children e)

let of_program ?(is_owner = fun (_ : Binding.t) -> false) ?(counted = false) (read : Kava_program.read) (facts : Program_facts.t) (escapes : Escapes.t) : t =
  let w =
    { facts; owner = "_start"; depth = 0; nested = 0; sources = B.create 32; refused = B.create 32; keys_used = B.create 32; seen = B.create 32;
      order = []; literals = Physical.create 32; literal_order = []; field_values = B.create 32 }
  in
  List.iter
    (fun (f : Program_facts.top_function) ->
      let d = f.definition in
      w.owner <- d.name;
      List.iteri (fun i _ -> let b = Binding.nth d.base i in if is_object facts b then add_source w b From_other) d.parameters.names;
      List.iter (statement w) d.statements)
    facts.function_order;
  w.owner <- "_start";
  List.iter (fun (s : statement) -> match s with Function_declaration _ -> () | _ -> statement w s) read.compilers_tree.statements;
  let parent = B.create 32 in
  let rec root b =
    match B.find_opt parent b with
    | Some p when Binding.compare p b <> 0 ->
        let r = root p in
        B.replace parent b r;
        r
    | _ -> b
  in
  List.iter
    (fun b ->
      List.iter
        (function
          | From_name c -> let rb = root b and rc = root c in if Binding.compare rb rc <> 0 then B.replace parent rb rc
          | From_site _ | From_other -> ())
        (Option.value ~default:[] (B.find_opt w.sources b)))
    w.order;
  let members = B.create 32 in
  List.iter (fun b -> let r = root b in B.replace members r (b :: Option.value ~default:[] (B.find_opt members r))) w.order;
  let t = { replaced = Physical.create 16; replaced_sites = Hashtbl.create 16; of_binding = B.create 16; decided = [] } in
  let decided = ref [] in
  B.iter
    (fun _ group_list ->
      let sources = List.concat_map (fun b -> Option.value ~default:[] (B.find_opt w.sources b)) group_list in
      let sites = List.filter_map (function From_site e -> Some e | From_name _ | From_other -> None) sources in
      let is_other : bool = List.exists (function From_other -> true | From_site _ | From_name _ -> false) sources in
      let text_keys b =
        match Program_facts.binding_kind facts b with
        | Some (Value_kind.Object fields) -> List.filter_map (fun (k, shape) -> if shape = Kava_types.Text then Some k else None) fields
        | _ -> []
      in
      let has_counted_text_field b : bool =
        counted
        &&
        let keys = text_keys b in
        keys <> []
        && (List.exists
              (fun s ->
                match s with
                | Object_lit (parts, _) -> List.exists (function Field { key; value } -> List.mem key keys && not (Constant_texts.is_constant value) | Object_spread _ -> true) parts
                | _ -> true)
              sites
           || List.exists (fun (k, v) -> List.mem k keys && not (match v with Some v -> Constant_texts.is_constant v | None -> false)) (Option.value ~default:[] (B.find_opt w.field_values b)))
      in
      let is_refused : bool = List.exists (fun b -> B.mem w.refused b || is_owner b || has_counted_text_field b) group_list in
      match sites with
      | [ s ] when not (is_other || is_refused) -> (
          let l = Physical.find w.literals s in
          let is_local : bool = match Escapes.site_at escapes s with Some ({ outcome = Local; _ } : Escapes.site) -> true | _ -> false in
          match literal_keys s, Escapes.site_index escapes s with
          | Some keys, Some n
            when is_local && l.bound = 1 && (not l.is_elsewhere)
                 && (not l.in_loop || List.length group_list = 1)
                 && (let written = Hashtbl.create 8 in
                     List.iter (fun k -> Hashtbl.replace written k ()) keys;
                     List.for_all
                       (fun b -> match B.find_opt w.keys_used b with Some used -> Hashtbl.fold (fun k () ok -> ok && Hashtbl.mem written k) used true | None -> true)
                       group_list) ->
              Physical.replace t.replaced s ();
              Hashtbl.replace t.replaced_sites n ();
              List.iter (fun b -> B.replace t.of_binding b n) group_list;
              let group = B.create 4 in
              List.iter (fun b -> B.replace group b ()) group_list;
              if List.exists (names_any group) (children s) then invalid_arg "Scalar_sites: a replaced literal reads its own group";
              decided := (n, (l.owner, (let met = Hashtbl.create 8 in List.filter (fun k -> if Hashtbl.mem met k then false else (Hashtbl.replace met k (); true)) keys))) :: !decided
          | _ -> ())
      | _ -> ())
    members;
  { t with decided = Long_lists.map snd (List.sort (fun (a, _) (b, _) -> compare a b) !decided) }

let is_replaced t e : bool = Physical.mem t.replaced e
let is_replaced_site t n : bool = Hashtbl.mem t.replaced_sites n
let site_of_binding t b = B.find_opt t.of_binding b

let dump t =
  String.concat "" (Long_lists.map (fun (owner, keys) -> Printf.sprintf "%s {%s} replaced\n" owner (String.concat ", " keys)) t.decided)
