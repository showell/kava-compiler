(* Which loops hand their passes' heap back at each jump back (W8's L4, the
   W8 plan's section 4, the Roc's PassReset.roc): a loop is proved when
   nothing a pass allocates is reachable, at the pass's end, from anything
   that outlives the pass. One entry, proved_loops; facts only, which Lower
   reads (the mark at the head, the reset at each jump back, the floor put
   back at each exit).

   A pass is the loop's test, body and update, and every function they may
   call; the For's init and a for-of's iterable run once, before the mark.
   Its allocations are Escapes' sites, the ones written in it and every one
   of its callees', but a literal Scalar_sites replaces (it allocates
   nothing). Each site's holders (Escapes.holders: every binding of
   its class or of a class holding it, and the for-ofs iterating one) say
   who may reach its value, through any unification Escapes made, so a
   value carried to the next pass, stored into older heap, written to a
   global or kept by a callee shows up there. A holder is harmless when its
   frame is gone at the jump back: a binding the pass itself declares (the
   loop's own for-of name too, bound again each pass), a for-of inside the
   pass, or anything of a function that can't be on the stack then, a
   function whose callee-first SCC number is below the loop's function's (a
   function that can reach another is numbered after it). A site whose
   value may reach a global or an unknown call refuses every loop around
   it, and a call into the loop's own SCC refuses its loop.

   What holders can't see refuses the loop, so a pass may hold only the
   forms the allow-list below (expression, statement) names: a growth no
   site makes (an item store, which grows at the length), process.argv
   (made once, kept in a global), a string's for-of (a character allocated
   each pass), a labelled jump and any form not listed are not on it. Each
   callee's body is held to the same list. A pass that allocates nothing
   has nothing to hand back, and is left.

   Linear, each part once:
   - each function is walked once, its loops a tree; each point that bears
     on a loop (a site, a call, a form off the list) is given the depth to
     which the loops around it may be proved, and each loop takes the least
     over its subtree, bottom up;
   - holders are asked once a class (Escapes.site_class), and a class's
     constraint on one function's loops is one node, the deepest loop
     around all its holders there, met against a site's own loop;
   - each SCC's summary, callee first: whether all it reaches is clean and
     allocates, and the classes it reaches that are held above it, at most
     [widest] (a wider SCC refuses the loops that call it). *)

open Ast

module B = Program_facts.Binding_table

module Statements = Hashtbl.Make (struct
  type t = Ast.statement
  let equal = ( == )
  let hash = Hashtbl.hash
end)

(* A loop in its function's tree of loops. *)
type node = {
  loop : statement;
  parent : node option;
  depth : int;  (* 1 for an outermost loop *)
  mutable least : int;  (* the least depth its pass's points allow *)
  mutable allocates : bool;
  mutable is_under_proved : bool;  (* it, or a loop around it, is proved *)
}

(* What bears on the loops around it. *)
type point = Site of expression | Call of string | Off_list

(* One function's walk. *)
type walk = {
  facts : Program_facts.t;
  escapes : Escapes.t;
  scalars : Scalar_sites.t;  (* a replaced literal allocates nothing: no site here *)
  name : string;
  mutable node : node option;  (* the innermost loop whose pass the walk is in *)
  mutable points : (node option * point) list;
  mutable nodes : node list;  (* newest first: children before their parents *)
  mutable is_clean : bool;
  mutable sites : expression list;
  bindings : (string * node option) B.t;  (* the program's: each binding's function and innermost loop *)
  iterations : (Lexer.source_position, string * node option) Hashtbl.t;  (* each for-of's function and the loop around it *)
}

let met w point =
  (match point with Off_list -> w.is_clean <- false | Site e -> w.sites <- e :: w.sites | Call _ -> ());
  w.points <- (w.node, point) :: w.points

let declared w (pattern : pattern) =
  match pattern with
  | Leaf (To_name (_, Local { binding; _ }, _)) -> B.replace w.bindings binding (w.name, w.node)
  | _ -> met w Off_list

(* A new string: an allocating site's, not a call's answer or a read; or a
   constant, which is never counted. *)
let is_new_text w (e : expression) : bool =
  match e with
  | Text _ | Template (_, [], _) -> true  (* a constant: never counted *)
  | _ ->
  match Escapes.site_at w.escapes e with
  | Some { form = Text_joined | Text_appended | Templated | Sliced | Joined | Stringified | Remade; _ } -> true
  | _ -> false

(* The allow-list of a pass's expressions. *)
let rec expression w (e : expression) =
  if Escapes.site_index w.escapes e <> None && not (Scalar_sites.is_replaced w.scalars e) then met w (Site e);
  match Map_forms.form ~kind_of:(Node_kinds.natural w.facts) e with
  (* A Map's or a Set's reads (get, has, size) allocate nothing and keep
     nothing (Escapes keeps no looked-up key), so a pass may make the key
     it looks up; a set, an add or a delete changes a collection the pass
     may not own (a growth's blocks, a key kept), and a walk holds its
     collection: those are off the list. *)
  | Some (Method { operation = Get | Has; receiver; key; _ }) -> expression w receiver; expression w key
  | Some (Size receiver) -> expression w receiver
  | Some (Method { operation = Put | Add | Delete; _ } | Iterator _ | Unwritten_method _) -> met w Off_list
  | None -> plain_expression w e

and plain_expression w (e : expression) =
  let each = List.iter (expression w) in
  let elements items = List.iter (function Single x -> expression w x | Spread _ -> met w Off_list) items in
  (* A string a store keeps (a field, an item, a literal's part, a push)
     takes a unit of its count (String_counts); a block the pass made and
     hands back would take that unit with it, so the string would never be
     freed. Only a new string, the pass's own, is stored. *)
  let kept (x : expression) =
    if Node_kinds.natural w.facts x = Some Value_kind.Text && not (is_new_text w x) then met w Off_list
  in
  (match e with
   | Assign { target = To_member _ | To_index _; value; _ } -> kept value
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
  | Assign { target = To_name (_, Local _, _); value; _ } -> expression w value
  | Assign { target = To_member (receiver, _); value; _ } -> each [ receiver; value ]
  | Update { target = To_name (_, Local _, _); _ } -> ()
  | Update { target = To_member (receiver, _); _ } -> expression w receiver
  | Array_lit (items, _) -> elements items
  | Object_lit (parts, _) -> List.iter (function Field { value; _ } -> expression w value | Object_spread _ -> met w Off_list) parts
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when B.mem w.facts.functions binding ->
      let _, (f : Program_facts.top_function) = B.find w.facts.functions binding in
      met w (Call f.definition.name);
      elements arguments
  | Call { arguments; _ } when Option.is_some (Global_conversions.called e) -> elements arguments
  | Call { callee = Name (("toNumber" | "toI32" | "toI64" | "wrapI32" | "divTrunc" | "divFloor" | "indexOfFrom"), (Global _ | Undeclared), _); arguments; _ }
  | Call { callee = Member { receiver = Name ("Math", Global _, _); _ }; arguments; _ }
  | Call { callee = Member { receiver = Name ("console", Global _, _); key = "log"; _ }; arguments; _ } ->
      elements arguments
  (* A Map or a Set made in a pass would be handed back at its jump back
     while a holder may outlive it: off the list. *)
  | New _ when Map_forms.is_made e -> met w Off_list
  (* `new Array(n).fill(v)`: a new array of scalars, as an array literal. *)
  | Call { callee = Member { receiver = New (Name ("Array", Global _, _), [ Single length ], _); key = "fill"; _ }; arguments = [ Single filler ]; _ } ->
      each [ length; filler ]
  | Call { callee = Member { receiver; key = "push" | "unshift" | "lastIndexOf" | "join" | "slice" | "charCodeAt" | "indexOf" | "includes"; _ }; arguments; _ } ->
      expression w receiver;
      elements arguments
  (* A split's pieces have no site of their own: a piece read into a name
     the pass outlives would be handed back under it, and no holder shows
     it. Off the list. *)
  | Call { callee = Member { key = "split"; _ }; _ } -> met w Off_list
  | Call { callee = Member { receiver; key; _ }; arguments; _ } when Option.is_some (String_methods.routine_of_key key) ->
      expression w receiver;
      elements arguments
  | _ -> met w Off_list

(* The allow-list of a pass's statements; a loop's own parts walked in its
   node, its init and iterable in the node around it. *)
and statement w (s : statement) =
  match s with
  | Expression e -> expression w e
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
          Option.iter (expression w) update;
          statement w body)
  (* A walk of a Map or a Set (Map_forms.walked) is off the list: its
     collection is the pass's to keep. *)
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
  (* After its inner loops: children before their parents. *)
  w.nodes <- node :: w.nodes

type t = { proved : unit Statements.t; in_proved : (int, unit) Hashtbl.t }

let is_escaping (site : Escapes.site) : bool =
  match site.outcome with
  | Local | Passed_down -> false
  | Escapes reasons -> List.exists (fun (r : Escapes.reason) -> r = Into_global || r = Unknown_call) reasons

let loop_depth = function Some n -> n.depth | None -> 0

(* The deepest loop around both. *)
let rec meet a b =
  match a, b with
  | None, _ | _, None -> None
  | Some x, Some y ->
      if x == y then a
      else if x.depth > y.depth then meet x.parent b
      else if y.depth > x.depth then meet a y.parent
      else meet x.parent y.parent

(* A class's constraint on one function's loops: none, every loop, or the
   loops around one node only. *)
type constraint_ = Unconstrained | Refused | Around of node option

(* The most classes an SCC's summary carries; a wider one refuses. *)
let widest = 32

(* The one entry: every proved loop of the program, and the sites written
   inside one. *)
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
  (* Each function walked once. *)
  let walked = Hashtbl.create 16 in
  List.iter
    (fun (name, parameters, statements) ->
      let w = { facts; escapes; scalars; name; node = None; points = []; nodes = []; is_clean = true; sites = []; bindings; iterations } in
      List.iter (fun b -> B.replace bindings b (name, None)) parameters;
      List.iter (statement w) statements;
      Hashtbl.replace walked name w)
    units;
  (* Tarjan's SCCs over the call graph, callee first, without recursion:
     each function's SCC number. *)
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
  (* A holder's function and loop. *)
  let placed (h : Escapes.holder) =
    match h with
    | Named b -> B.find_opt bindings b
    | Iterated at -> Hashtbl.find_opt iterations at
  in
  (* Each class's holders, asked once: its highest rank, and its holders by
     rank. *)
  let classes = Hashtbl.create 64 in
  let class_info e =
    match Escapes.site_class escapes e with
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
              (Escapes.holders escapes e);
            let info = (!highest, by_rank) in
            Hashtbl.replace classes c info;
            Some (c, info))
  in
  (* A class's constraint on [name]'s loops, once a class and function:
     a holder ranked above it refuses; those of its rank must be its own,
     and the loops they are in bound the proof. *)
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
  (* Each SCC's summary, callee first, made when a loop's pass first calls
     into it (a program's other functions ask no holders). *)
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
            (fun e ->
              (match Escapes.site_at escapes e with Some s when is_escaping s -> clean_so_far := false | _ -> ());
              Option.iter add (class_info e))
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
  (* Each function's points, met against its loops; each loop the least of
     its subtree, bottom up. *)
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
                | Site e -> (
                    let is_escaping_site : bool = match Escapes.site_at escapes e with Some s -> is_escaping s | None -> false in
                    if is_escaping_site then (0, true)
                    else match class_info e with Some info -> (depth_allowed node (constraint_on info name), true) | None -> (max_int, true))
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
      (* Children before parents (each node listed after its inner ones
         were, so newest first is parents first: walk the reverse). *)
      List.iter
        (fun n ->
          match n.parent with
          | Some p -> p.least <- min p.least n.least; if n.allocates then p.allocates <- true
          | None -> ())
        (List.rev w.nodes);
      (* Parents first: each node proved, or under a proved one. *)
      List.iter
        (fun n ->
          let is_proved : bool = n.allocates && n.least >= n.depth in
          if is_proved then Statements.replace t.proved n.loop ();
          n.is_under_proved <- is_proved || (match n.parent with Some p -> p.is_under_proved | None -> false))
        w.nodes;
      (* The sites inside a proved loop: no slot may keep their values. *)
      List.iter
        (fun (node, point) ->
          match node, point with
          | Some n, Site e when n.is_under_proved -> Option.iter (fun k -> Hashtbl.replace t.in_proved k ()) (Escapes.site_index escapes e)
          | _ -> ())
        w.points)
    units;
  t

(* Whether [loop] is proved: Lower marks its head, resets at each jump
   back and puts the floor back at each exit. *)
let is_proved t loop : bool = Statements.mem t.proved loop

(* The review aid: how many loops are proved. *)
let proved_count t = Statements.length t.proved

(* Whether site [n] is written inside a proved loop: its value is handed
   back by the reset, so no slot may keep it (no O1, O2 or append). *)
let is_in_proved_loop t n : bool = Hashtbl.mem t.in_proved n
