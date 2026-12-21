open Ast

module B = Program_facts.Binding_table

module Statements = Hashtbl.Make (struct
  type t = Ast.statement
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type node = {
  loop : statement;
  parent : node option;
  depth : int;
  mutable least : int;
  mutable allocates : bool;
  mutable is_under_proved : bool;
}

type point = Site of int | Call of string | Off_list

type walk = {
  facts : Program_facts.t;
  escapes : Escapes.t;
  scalars : Scalar_sites.t;
  name : string;
  mutable node : node option;
  mutable points : (node option * point) list;
  mutable nodes : node list;
  mutable is_clean : bool;
  mutable sites : int list;
  bindings : (string * node option) B.t;
  iterations : (Lexer.source_position, string * node option) Hashtbl.t;
}

let met w point =
  (match point with Off_list -> w.is_clean <- false | Site n -> w.sites <- n :: w.sites | Call _ -> ());
  w.points <- (w.node, point) :: w.points

let declared w (pattern : pattern) =
  match pattern with
  | Leaf (To_name (_, Local { binding; _ }, _)) -> B.replace w.bindings binding (w.name, w.node)
  | _ -> met w Off_list

let is_new_text w (e : expression) : bool =
  match e with
  | Text _ | Template (_, [], _) -> true
  | _ ->
  match Escapes.site_at w.escapes e with
  | Some { form = Text_joined | Text_appended | Templated | Sliced | Joined | Stringified | Remade; _ } -> true
  | _ -> false

let rec expression w (e : expression) =
  (match Escapes.site_index w.escapes e with Some n when not (Scalar_sites.is_replaced w.scalars e) -> met w (Site n) | _ -> ());
  match Map_forms.form ~kind_of:(Node_kinds.natural w.facts) e with
  | Some (Method { operation = Get | Has; receiver; key; _ }) -> expression w receiver; expression w key
  | Some (Size receiver) -> expression w receiver
  | Some (Method { operation = Put | Add | Delete; _ } | Iterator _ | Unwritten_method _) -> met w Off_list
  | None -> plain_expression w e

and plain_expression w (e : expression) =
  let each = List.iter (expression w) in
  let elements items = List.iter (function Single x -> expression w x | Spread _ -> met w Off_list) items in
  let kept = kept_text w in
  (match e with
   | Array_lit (items, _) -> List.iter (function Single x -> kept x | Spread _ -> ()) items
   | Object_lit (parts, _) -> List.iter (function Field { value; _ } -> kept value | Object_spread _ -> ()) parts
   | Call { callee = Member { key = "push" | "unshift"; _ }; arguments; _ } -> List.iter (function Single x -> kept x | Spread _ -> ()) arguments
   | Call { callee = Member { receiver; key = "slice"; _ }; _ } when Node_kinds.natural w.facts receiver = Some (Value_kind.Array Kava_types.Text) -> met w Off_list
   | _ -> ());
  match e with
  | Number _ | Boolean _ | Text _ | Null | Undefined -> ()
  | Name (_, Local _, _) -> ()
  | Name (("NaN" | "Infinity"), Global _, _) -> ()
  | Unary { operand; _ } -> expression w operand
  | Binary { left; right; _ } | Logical (_, left, right) -> each [ left; right ]
  | Conditional (a, b, c) -> each [ a; b; c ]
  | Template (_, items, _) -> each items
  | Member { receiver = Name ("process", _, _); key = "argv"; _ } -> met w Off_list
  | Member { receiver = Name ("Math", Global _, _); _ } -> ()
  | Member { receiver; _ } -> expression w receiver
  | Index { receiver; key; _ } -> each [ receiver; key ]
  | Array_lit (items, _) -> elements items
  | Object_lit (parts, _) -> List.iter (function Field { value; _ } -> expression w value | Object_spread _ -> met w Off_list) parts
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when B.mem w.facts.functions binding ->
      let _, (f : Program_facts.top_function) = B.find w.facts.functions binding in
      met w (Call f.definition.name);
      elements arguments
  | Call { arguments; _ } when Option.is_some (Global_conversions.called e) -> elements arguments
  | Call { callee = Name (("toNumber" | "toI32" | "toI64" | "wrapI32" | "divTrunc" | "divFloor" | "indexOfFrom"), (Global _ | Undeclared), _); arguments; _ }
  | Call { callee = Member { receiver = Name ("Math", Global _, _); _ }; arguments; _ } ->
      elements arguments
  | Call { callee; arguments; _ } when Ast.is_print_line callee ->
      elements arguments
  | New _ when Map_forms.is_made e -> met w Off_list
  | Call { callee = Member { receiver = New (Name ("Array", Global _, _), [ Single length ], _); key = "fill"; _ }; arguments = [ Single filler ]; _ } ->
      each [ length; filler ]
  | Call { callee = Member { receiver; key = "push" | "unshift" | "lastIndexOf" | "join" | "slice" | "indexOf" | "includes"; _ }; arguments; _ } ->
      expression w receiver;
      elements arguments
  | Call { callee = Member { receiver; key; _ }; arguments; _ }
    when Node_kinds.natural w.facts receiver = Some Value_kind.Text
         && (match Builtin_table.text_method_named key with Some m -> (Builtin_table.text_facts m).role = Builtin_table.Query | None -> false) ->
      expression w receiver;
      elements arguments
  | Call { callee = Member { key = "split"; _ }; _ } -> met w Off_list
  | Call { callee = Member { receiver; key; _ }; arguments; _ } when Option.is_some (String_methods.routine_of_key key) ->
      expression w receiver;
      elements arguments
  | _ -> met w Off_list

and kept_text w (x : expression) = if Node_kinds.natural w.facts x = Some Value_kind.Text && not (is_new_text w x) then met w Off_list

and written w (wr : write) =
  Option.iter (fun n -> met w (Site n)) (Escapes.write_site_index w.escapes wr);
  (match wr with Assign { target = To_member _ | To_index _; value; _ } -> kept_text w value | _ -> ());
  match wr with
  | Assign { target = To_name (_, Local _, _); value; _ } -> expression w value
  | Assign { target = To_member (receiver, _); value; _ } -> List.iter (expression w) [ receiver; value ]
  | Update { target = To_name (_, Local _, _); _ } -> ()
  | Update { target = To_member (receiver, _); _ } -> expression w receiver
  | _ -> met w Off_list

and statement w (s : statement) =
  match s with
  | Expression e -> expression w e
  | Effect wr -> written w wr
  | Declare (_, declarators) ->
      List.iter
        (fun (d : declarator) ->
          declared w d.pattern;
          match d.init with Some init -> expression w init | None -> ())
        declarators
  | Empty -> ()
  | If (test, yes, no) -> expression w test; statement w yes; statement w no
  | Block_statement { statements; _ } -> List.iter (statement w) statements
  | Return Undefined -> ()
  | Return e -> expression w e
  | Break None | Continue None -> ()
  | Switch { discriminant; cases; _ } ->
      expression w discriminant;
      List.iter
        (fun (case : case) ->
          Option.iter (expression w) case.test;
          List.iter (statement w) case.statements)
        cases
  | While { test; body; _ } -> inside w s (fun () -> expression w test; statement w body)
  | For { init; test; update; body; _ } ->
      statement w init;
      inside w s (fun () ->
          Option.iter (expression w) test;
          Option.iter (fun (u : loop_update) -> match u with Stepped_by wr -> written w wr | Evaluated e -> expression w e) update;
          statement w body)
  | For_of { iterable; _ } when Map_forms.walked ~kind_of:(Node_kinds.natural w.facts) iterable <> None -> met w Off_list
  | For_of { pattern; iterable; body; position; _ } ->
      expression w iterable;
      Hashtbl.replace w.iterations position (w.name, w.node);
      inside w s (fun () ->
          if Node_kinds.natural w.facts iterable = Some Value_kind.Text then met w Off_list;
          declared w pattern;
          statement w body)
  | Function_declaration _ | Break (Some _) | Continue (Some _) | Labelled _ | Throw _ | Try _ -> met w Off_list

and inside w loop walk_pass =
  let around = w.node in
  let node =
    { loop; parent = around; depth = (match around with Some n -> n.depth + 1 | None -> 1); least = max_int; allocates = false;
      is_under_proved = false }
  in
  w.node <- Some node;
  walk_pass ();
  w.node <- around;
  w.nodes <- node :: w.nodes

type t = { proved : unit Statements.t; in_proved : (int, unit) Hashtbl.t }

let is_escaping (site : Escapes.site) : bool =
  match site.outcome with
  | Local | Passed_down -> false
  | Escapes reasons -> List.exists (fun (r : Escapes.reason) -> r = Into_global || r = Unknown_call) reasons

let loop_depth = function Some n -> n.depth | None -> 0

let rec meet a b =
  match a, b with
  | None, _ | _, None -> None
  | Some x, Some y ->
      if x == y then a
      else if x.depth > y.depth then meet x.parent b
      else if y.depth > x.depth then meet a y.parent
      else meet x.parent y.parent

type constraint_ = Unconstrained | Refused | Around of node option

let widest = 32

let proved_loops (read : Kava_program.read) (facts : Program_facts.t) (escapes : Escapes.t) (scalars : Scalar_sites.t) : t =
  let bindings = B.create 64 and iterations = Hashtbl.create 16 in
  let units =
    ("_start", [], read.compilers_tree.statements)
    :: Long_lists.map
         (fun (f : Program_facts.top_function) ->
           let d = f.definition in
           (d.name, Long_lists.mapi (fun i _ -> Binding.nth d.base i) d.parameters.names, d.statements))
         facts.function_order
  in
  let walked = Hashtbl.create 16 in
  List.iter
    (fun (name, parameters, statements) ->
      let w = { facts; escapes; scalars; name; node = None; points = []; nodes = []; is_clean = true; sites = []; bindings; iterations } in
      List.iter (fun b -> B.replace bindings b (name, None)) parameters;
      List.iter (statement w) statements;
      Hashtbl.replace walked name w)
    units;
  let number = Hashtbl.create 16 and members = Hashtbl.create 16 in
  let () =
    let index = Hashtbl.create 16 and low = Hashtbl.create 16 and on_stack = Hashtbl.create 16 in
    let stack = ref [] and next = ref 0 and count = ref 0 in
    let visit root =
      let enter v =
        Hashtbl.replace index v !next; Hashtbl.replace low v !next; incr next;
        stack := v :: !stack; Hashtbl.replace on_stack v ()
      in
      enter root;
      let frames = ref [ (root, ref (Escapes.callees escapes root)) ] in
      while !frames <> [] do
        match !frames with
        | [] -> ()
        | (v, rest) :: outer -> (
            match !rest with
            | x :: more ->
                rest := more;
                if not (Hashtbl.mem index x) then begin enter x; frames := (x, ref (Escapes.callees escapes x)) :: !frames end
                else if Hashtbl.mem on_stack x then Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find index x))
            | [] ->
                frames := outer;
                (match outer with (u, _) :: _ -> Hashtbl.replace low u (min (Hashtbl.find low u) (Hashtbl.find low v)) | [] -> ());
                if Hashtbl.find low v = Hashtbl.find index v then begin
                  let c = !count in
                  incr count;
                  let rec pop () =
                    match !stack with
                    | x :: below ->
                        stack := below; Hashtbl.remove on_stack x;
                        Hashtbl.replace number x c; Hashtbl.add members c x;
                        if x <> v then pop ()
                    | [] -> ()
                  in
                  pop ()
                end)
      done
    in
    List.iter (fun (name, _, _) -> if not (Hashtbl.mem index name) then visit name) units
  in
  let scc_number name = match Hashtbl.find_opt number name with Some n -> n | None -> max_int in
  let placed (h : Escapes.holder) =
    match h with
    | Named b -> B.find_opt bindings b
    | Iterated at -> Hashtbl.find_opt iterations at
  in
  let classes = Hashtbl.create 64 in
  let class_info n =
    match Some (Escapes.site_class_of_index escapes n) with
    | None -> None
    | Some c -> (
        match Hashtbl.find_opt classes c with
        | Some info -> Some (c, info)
        | None ->
            let by_rank = Hashtbl.create 4 and highest = ref (-1) in
            List.iter
              (fun h ->
                let r = match placed h with Some (o, _) -> scc_number o | None -> max_int in
                highest := max !highest r;
                Hashtbl.add by_rank r h)
              (Escapes.holders_of_index escapes n);
            let info = (!highest, by_rank) in
            Hashtbl.replace classes c info;
            Some (c, info))
  in
  let constraints = Hashtbl.create 64 in
  let constraint_on (c, (highest, by_rank)) name =
    let mine = scc_number name in
    if highest > mine then Refused
    else
      match Hashtbl.find_opt constraints (c, name) with
      | Some k -> k
      | None ->
          let k =
            List.fold_left
              (fun k h ->
                match k, placed h with
                | Refused, _ -> Refused
                | Unconstrained, Some (o, node) when o = name -> Around node
                | Around a, Some (o, node) when o = name -> Around (meet a node)
                | _ -> Refused)
              Unconstrained (Hashtbl.find_all by_rank mine)
          in
          Hashtbl.replace constraints (c, name) k;
          k
  in
  let depth_allowed node = function Unconstrained -> max_int | Refused -> 0 | Around a -> loop_depth (meet node a) in
  let clean = Hashtbl.create 16 and allocating = Hashtbl.create 16 and above = Hashtbl.create 16 in
  let rec summarized c =
    if not (Hashtbl.mem clean c) then begin
      let clean_so_far : bool ref = ref true and allocates = ref false and found = Hashtbl.create 8 in
      let add ((id, (highest, _)) as info) = if highest > c && not (Hashtbl.mem found id) then Hashtbl.replace found id info in
      List.iter
        (fun name ->
          let w = Hashtbl.find walked name in
          if not w.is_clean then clean_so_far := false;
          if w.sites <> [] then allocates := true;
          List.iter
            (fun n ->
              if is_escaping (Escapes.site_of_index escapes n) then clean_so_far := false;
              Option.iter add (class_info n))
            w.sites;
          List.iter
            (fun callee ->
              let d = scc_number callee in
              if d <> c then begin
                summarized d;
                if not (Option.value ~default:false (Hashtbl.find_opt clean d)) then clean_so_far := false;
                if Option.value ~default:false (Hashtbl.find_opt allocating d) then allocates := true;
                match Hashtbl.find_opt above d with Some infos -> List.iter add infos | None -> clean_so_far := false
              end)
            (Escapes.callees escapes name))
        (Hashtbl.find_all members c);
      let is_narrow : bool = Hashtbl.length found <= widest in
      Hashtbl.replace clean c (!clean_so_far && is_narrow);
      Hashtbl.replace allocating c !allocates;
      Hashtbl.replace above c (if is_narrow then Hashtbl.fold (fun _ info acc -> info :: acc) found [] else [])
    end
  in
  let t = { proved = Statements.create 16; in_proved = Hashtbl.create 64 } in
  List.iter
    (fun (name, _, _) ->
      let w = Hashtbl.find walked name in
      let mine = scc_number name in
      List.iter
        (fun (node, point) ->
          match node with
          | None -> ()
          | Some n ->
              let allowed, allocates =
                match point with
                | Off_list -> (0, false)
                | Site n -> (
                    let is_escaping_site : bool = is_escaping (Escapes.site_of_index escapes n) in
                    if is_escaping_site then (0, true)
                    else match class_info n with Some info -> (depth_allowed node (constraint_on info name), true) | None -> (max_int, true))
                | Call callee ->
                    let d = scc_number callee in
                    if d <> max_int then summarized d;
                    let allocates = Option.value ~default:false (Hashtbl.find_opt allocating d) in
                    if d = mine || not (Option.value ~default:false (Hashtbl.find_opt clean d)) then (0, allocates)
                    else
                      ( List.fold_left (fun a info -> min a (depth_allowed node (constraint_on info name))) max_int
                          (Option.value ~default:[] (Hashtbl.find_opt above d)),
                        allocates )
              in
              n.least <- min n.least allowed;
              if allocates then n.allocates <- true)
        w.points;
      List.iter
        (fun n ->
          match n.parent with
          | Some p -> p.least <- min p.least n.least; if n.allocates then p.allocates <- true
          | None -> ())
        (List.rev w.nodes);
      List.iter
        (fun n ->
          let is_proved : bool = n.allocates && n.least >= n.depth in
          if is_proved then Statements.replace t.proved n.loop ();
          n.is_under_proved <- is_proved || (match n.parent with Some p -> p.is_under_proved | None -> false))
        w.nodes;
      List.iter
        (fun (node, point) ->
          match node, point with
          | Some n, Site k when n.is_under_proved -> Hashtbl.replace t.in_proved k ()
          | _ -> ())
        w.points)
    units;
  t

let is_proved t loop : bool = Statements.mem t.proved loop

let proved_count t = Statements.length t.proved

let is_in_proved_loop t n : bool = Hashtbl.mem t.in_proved n
