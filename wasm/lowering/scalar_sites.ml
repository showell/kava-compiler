(* Scalar replacement's decisions: scalar_sites.mli says the rule. One walk
   of each function (and of `_start`'s top-level code) gathers, for every
   binding of an object kind, its sources (a literal bound to it as a whole
   statement, another such binding copied into it, or anything else) and
   whether any use of it falls outside the allow-list, with the keys its
   uses name; and, for every object literal, whether it is met anywhere but
   as a whole statement's bound value. Then the bindings joined by copies
   are grouped (a union-find), and each group with exactly one source, a
   literal, is decided against the rule. Linear: each node is met once,
   each union near-constant, each group read once. Escapes' Local is read
   as the first condition, never derived here. *)

open Ast

module B = Program_facts.Binding_table

module Physical = Hashtbl.Make (struct
  type t = Ast.expression
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type source = From_site of expression | From_name of Binding.t | From_other

(* An object literal as the walk met it. *)
type literal = { owner : string; mutable bound : int; mutable is_elsewhere : bool; in_loop : bool }

type walk = {
  facts : Program_facts.t;
  mutable owner : string;
  mutable depth : int;  (* the loops around the walk's place *)
  mutable nested : int;  (* the function values around the walk's place, inside its function *)
  sources : source list B.t;
  refused : unit B.t;
  keys_used : (string, unit) Hashtbl.t B.t;  (* each binding's keys its uses name, each once *)
  seen : unit B.t;
  mutable order : Binding.t list;  (* every object binding met, newest first *)
  literals : literal Physical.t;
  mutable literal_order : expression list;  (* newest first *)
  field_values : (string * expression) list B.t;  (* each named object's field stores: the key and the value given *)
}

let is_object (facts : Program_facts.t) binding : bool =
  match Program_facts.binding_kind facts binding with Some (Value_kind.Object _) -> true | _ -> false

let noted w b = if not (B.mem w.seen b) then begin B.replace w.seen b (); w.order <- b :: w.order end
(* Inside a nested function every object binding met is refused: a closure
   may keep it, and its uses there are no longer the function's own. *)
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

(* Every expression directly inside [e]. *)
let children (e : expression) : expression list =
  let elements items = Long_lists.map (function Single x | Spread (x, _) -> x) items in
  match e with
  | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ | Function _ -> []
  | Template (_, xs, _) -> xs
  | Array_lit (items, _) -> elements items
  | Object_lit parts -> Long_lists.map (function Field { value; _ } -> value | Object_spread (x, _) -> x) parts
  | Unary { operand; _ } -> [ operand ]
  | Binary { left; right; _ } | Logical (_, left, right) -> [ left; right ]
  | Conditional (a, b, c) -> [ a; b; c ]
  | Assign { target; value; _ } -> (
      match target with
      | To_name _ -> [ value ]
      | To_member (receiver, _) -> [ receiver; value ]
      | To_index { receiver; key; _ } -> [ receiver; key; value ])
  | Update { target; _ } -> (
      match target with To_name _ -> [] | To_member (receiver, _) -> [ receiver ] | To_index { receiver; key; _ } -> [ receiver; key ])
  | Member { receiver; _ } | Optional_member { receiver; _ } -> [ receiver ]
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> [ receiver; key ]
  | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } -> callee :: elements arguments
  | Chain x | Destructure (_, x, _) | Instance (_, x) -> [ x ]
  | New (callee, items, _) -> callee :: elements items
  | Instance_of (a, b, _, _) -> [ a; b ]

let object_local w (e : expression) =
  match e with Name (_, Local { binding; _ }, _) when is_object w.facts binding -> Some binding | _ -> None

(* An expression in any place but a whole statement's bound value: each
   object binding it names is refused, unless as the receiver of a key. *)
let rec expression w (e : expression) =
  match e with
  | Name (_, Local { binding; _ }, _) -> if is_object w.facts binding then refuse w binding
  | Object_lit _ -> literal_met w e ~is_bound:false; List.iter (expression w) (children e)
  | Member { receiver; key; _ } -> received w receiver key
  | Assign { target = To_member (receiver, key); value; operator; _ } ->
      (* A value given to a field of a named object (Set), or changed in
         place (`b.k += x`, never a constant), kept for the string fields'
         rule below. *)
      (match receiver with
       | Name (_, Local { binding; _ }, _) ->
           let given = match operator with Set -> value | Combine _ | Logically _ -> e in
           B.replace w.field_values binding ((key, given) :: Option.value ~default:[] (B.find_opt w.field_values binding))
       | _ -> ());
      received w receiver key;
      expression w value
  | Update { target = To_member (receiver, key); _ } -> received w receiver key
  | Assign { target = To_name (_, Local { binding; _ }, _); value; _ } ->
      (* An assignment used as a value: its object is a value here. *)
      if is_object w.facts binding then add_source w binding From_other;
      expression w value
  | Function f -> nested_walk w f.statements
  | _ -> List.iter (expression w) (children e)

and received w receiver key =
  match object_local w receiver with Some b -> key_used w b key | None -> expression w receiver

(* `b = v` or `const b = v`, a whole statement, b of an object kind. *)
and bound w b (v : expression) =
  match v with
  | Object_lit _ -> add_source w b (From_site v); literal_met w v ~is_bound:true; List.iter (expression w) (children v)
  | Name (_, Local { binding = c; _ }, _) when is_object w.facts c -> add_source w b (From_name c); noted w c
  | _ -> add_source w b From_other; expression w v

and statement w (s : statement) =
  let looped walk = w.depth <- w.depth + 1; walk (); w.depth <- w.depth - 1 in
  match s with
  | Expression (Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ }) when is_object w.facts binding ->
      bound w binding value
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
      (* The update is lowered as a statement (Lower's loop). *)
      looped (fun () -> Option.iter (expression w) test; Option.iter (fun u -> statement w (Expression u)) update; statement w body)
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

(* A function value's or a nested declaration's body: walked, each object
   binding it names refused (refused_if_nested, and `expression`'s names). *)
and nested_walk w statements =
  w.nested <- w.nested + 1;
  List.iter (statement w) statements;
  w.nested <- w.nested - 1

type t = {
  replaced : unit Physical.t;
  replaced_sites : (int, unit) Hashtbl.t;
  of_binding : int B.t;
  decided : (string * string list) list;  (* in written order, for the dump *)
}

let literal_keys (e : expression) =
  match e with
  | Object_lit parts ->
      if List.exists (function Object_spread _ -> true | Field _ -> false) parts then None
      else Some (List.filter_map (function Field { key; _ } -> Some key | Object_spread _ -> None) parts)
  | _ -> None

(* Whether [e] names one of [group]'s bindings anywhere inside it. *)
let rec names_any group (e : expression) : bool =
  match e with
  | Name (_, Local { binding; _ }, _) -> B.mem group binding
  | Assign { target = To_name (_, Local { binding; _ }, _); _ } when B.mem group binding -> true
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
  (* `_start`'s top-level declarations were walked above, each its own. *)
  List.iter (fun (s : statement) -> match s with Function_declaration _ -> () | _ -> statement w s) read.compilers_tree.statements;
  (* The groups: bindings joined by copies. *)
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
      (* An owner's literal is never replaced (Owned_frees): its release walks
         the record's fields, which a replaced literal keeps in locals. *)
      (* In a module that counts strings (String_counts), a record whose
         string field is given anything but a constant is never replaced:
         its field would be a local holding a counted string no scope drops.
         A constant needs no count (the code review's finding 3). *)
      let is_constant (v : expression) : bool = match v with Text _ | Template (_, [], _) -> true | _ -> false in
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
                | Object_lit parts -> List.exists (function Field { key; value } -> List.mem key keys && not (is_constant value) | Object_spread _ -> true) parts
                | _ -> true)
              sites
           || List.exists (fun (k, v) -> List.mem k keys && not (is_constant v)) (Option.value ~default:[] (B.find_opt w.field_values b)))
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
              (* A literal can't read its own group: one group's one source is S,
                 so its binding is declared `const b = S` (where kava refuses
                 a read of b before it is set) or declared as a copy of a
                 binding that is itself set from S first, so S's values never
                 meet a value of S's. Its fields are set in place; a read here
                 would see a half-set object. *)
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
