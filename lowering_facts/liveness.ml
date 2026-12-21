open Ast

module Bits = struct
  type t = int array

  let words count = (count + 62) / 63
  let empty count : t = Array.make (words count) 0
  let full count : t = Array.init (words count) (fun w -> if (w + 1) * 63 <= count then -1 lsr 1 else (1 lsl (count - w * 63)) - 1)
  let add (s : t) i : t = let c = Array.copy s in c.(i / 63) <- c.(i / 63) lor (1 lsl (i mod 63)); c
  let remove (s : t) i : t = let c = Array.copy s in c.(i / 63) <- c.(i / 63) land lnot (1 lsl (i mod 63)); c
  let union (a : t) (b : t) : t = Array.mapi (fun w x -> x lor b.(w)) a
  let inter (a : t) (b : t) : t = Array.mapi (fun w x -> x land b.(w)) a
  let mem (s : t) i : bool = s.(i / 63) land (1 lsl (i mod 63)) <> 0
end

module Statements = Hashtbl.Make (struct
  type t = Ast.statement
  let equal = ( == )
  let hash = Hashtbl.hash
end)

type target = { labels : int list; is_loop : bool; within_loop : bool; exit : Bits.t; continue_at : Bits.t; depth : int }

type walk = {
  facts : Program_facts.t;
  escapes : Escapes.t;
  index : int Program_facts.Binding_table.t;
  count : int;
  answers : Escapes.holder list option array;
  bindings : Binding.t array;
  summaries : (Bits.t * Bits.t) option Statements.t;
  mutable iterating : Lexer.source_position list;
  mutable lowest : int;
  after : Escapes.holder list Statements.t;
  looped : unit Statements.t;
}

let gen_binding w binding live =
  match Program_facts.Binding_table.find_opt w.index binding with Some i -> Bits.add live i | None -> live

let gen w (e : expression) live = match e with Name (_, Local { binding; _ }, _) -> gen_binding w binding live | _ -> live

let killed w binding live =
  match Program_facts.Binding_table.find_opt w.index binding with Some i -> Bits.remove live i | None -> live

let live_holders w live =
  let found = ref (List.rev_map (fun at -> Escapes.Iterated at) w.iterating) in
  Array.iteri
    (fun word bits ->
      let rest = ref bits in
      while !rest <> 0 do
        let low = !rest land (- !rest) in
        let rec bit_index b k = if b = 1 then k else bit_index (b lsr 1) (k + 1) in
        found := Escapes.Named w.bindings.(word * 63 + bit_index low 0) :: !found;
        rest := !rest lxor low
      done)
    live;
  !found

let answer w ~recording (e : expression) live =
  if recording then
    match Escapes.site_index w.escapes e with
    | Some n -> w.answers.(n) <- Some (live_holders w live)
    | None -> ()

let rec expr w ~recording (e : expression) live =
  answer w ~recording e live;
  let before_all items live = List.fold_left (fun live x -> expr w ~recording x live) live (List.rev items) in
  let elements items = List.rev (List.fold_left (fun acc el -> match el with Single x | Spread (x, _) -> x :: acc) [] items) in
  match e with
  | Name _ -> gen w e live
  | Number _ | Boolean _ | Text _ | Null | Undefined -> live
  | Conditional (test, yes, no) -> expr w ~recording test (Bits.union (expr w ~recording yes live) (expr w ~recording no live))
  | Logical (_, left, right) -> expr w ~recording left (Bits.union live (expr w ~recording right live))
  | Unary { operand; _ } -> expr w ~recording operand live
  | Binary { left; right; _ } -> before_all [ left; right ] live
  | Template (_, items, _) -> before_all items live
  | Member { receiver; _ } | Optional_member { receiver; _ } -> expr w ~recording receiver live
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> before_all [ receiver; key ] live
  | Call { callee = Member { receiver = New (Name ("Array", Global _, _), [ Single length ], _); key = "fill"; _ }; arguments = [ Single filler ]; _ } ->
      before_all [ length; filler ] live
  | Call { callee = Member { receiver; _ }; arguments; _ } -> before_all (receiver :: elements arguments) live
  | Call { arguments; _ } | Optional_call { arguments; _ } -> before_all (elements arguments) live
  | Array_lit (items, _) -> before_all (elements items) live
  | Object_lit (parts, _) ->
      before_all (List.rev (List.fold_left (fun acc part -> match part with Field { value; _ } | Object_spread (value, _) -> value :: acc) [] parts)) live
  | Chain inner -> expr w ~recording inner live
  | New _ when Map_forms.is_made e -> live
  | Function _ | New _ | Instance _ | Instance_of _ -> Facts_refusal.refuse "a function value, a destructuring, `new`, a class instance or `instanceof`"
  | Written _ -> .

and write_live w ~recording (wr : write) live =
  (if recording then match Escapes.write_site_index w.escapes wr with Some n -> w.answers.(n) <- Some (live_holders w live) | None -> ());
  let before_all items live = List.fold_left (fun live x -> expr w ~recording x live) live (List.rev items) in
  match wr with
  | Assign { target = To_name (_, Local { binding; _ }, _); operator; value; _ } ->
      let after = killed w binding live in
      let after = match operator with Set -> after | Combine _ | Logically _ -> gen_binding w binding after in
      expr w ~recording value after
  | Assign { target = To_name _; value; _ } -> expr w ~recording value live
  | Assign { target = To_member (receiver, _); value; _ } -> expr w ~recording receiver (expr w ~recording value live)
  | Assign { target = To_index { receiver; key; _ }; value; _ } -> before_all [ receiver; key; value ] live
  | Update { target = To_member (receiver, _); _ } -> expr w ~recording receiver live
  | Update _ -> live
  | Destructure _ -> Facts_refusal.refuse "a function value, a destructuring, `new`, a class instance or `instanceof`"

let jump_target targets ~is_continue (label : label option) =
  let rec go = function
    | [] -> invalid_arg "Liveness: a jump with no target"
    | t :: rest -> (
        match label with
        | Some l -> if List.mem l t.labels then t else go rest
        | None -> if t.is_loop || not is_continue then t else go rest)
  in
  go targets

let next_depth targets = match targets with t :: _ -> t.depth + 1 | [] -> 0

let within_loop targets = match targets with t :: _ -> t.within_loop | [] -> false

let rec stmt w ~recording targets (s : statement) live =
  (match s with
   | (Expression _ | Effect _ | Declare _) when recording ->
       Statements.replace w.after s (live_holders w live);
       if within_loop targets then Statements.replace w.looped s ()
   | _ -> ());
  match s with
  | Expression e -> expr w ~recording e live
  | Effect wr -> write_live w ~recording wr live
  | Declare (_, declarators) ->
      List.fold_left
        (fun live (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, _)), Some init -> expr w ~recording init (killed w binding live)
          | _, Some init -> expr w ~recording init live
          | _, None -> live)
        live (List.rev declarators)
  | Function_declaration _ | Empty -> live
  | If (test, yes, no) -> expr w ~recording test (Bits.union (stmt w ~recording targets yes live) (stmt w ~recording targets no live))
  | Block_statement { statements; _ } -> statements_before w ~recording targets statements live
  | Return Undefined -> Bits.empty w.count
  | Return e -> expr w ~recording e (Bits.empty w.count)
  | Throw (e, _) -> expr w ~recording e (Bits.empty w.count)
  | Break label ->
      let t = jump_target targets ~is_continue:false label in
      w.lowest <- min w.lowest t.depth;
      t.exit
  | Continue label ->
      let t = jump_target targets ~is_continue:true label in
      w.lowest <- min w.lowest t.depth;
      t.continue_at
  | Labelled (_, inner) -> stmt w ~recording targets inner live
  | Switch { discriminant; cases; _ } ->
      let frame = { labels = []; is_loop = false; within_loop = within_loop targets; exit = live; continue_at = live; depth = next_depth targets } in
      let targets = frame :: targets in
      let entries, _ =
        List.fold_left
          (fun (entries, after) (case : case) ->
            let entry = statements_before w ~recording targets case.statements after in
            (entry :: entries, entry))
          ([], live) (List.rev cases)
      in
      let any = List.fold_left Bits.union live entries in
      let tests = List.fold_left (fun acc (case : case) -> match case.test with Some t -> t :: acc | None -> acc) [] cases in
      expr w ~recording discriminant (List.fold_left (fun live t -> expr w ~recording t live) any tests)
  | Try { block; handler; finalizer } ->
      let after = match finalizer with Some f -> statements_before w ~recording targets f.statements live | None -> live in
      let handled = match handler with Some h -> statements_before w ~recording targets h.body.statements after | None -> after in
      Bits.union handled (statements_before w ~recording targets block.statements after)
  | While _ | For _ | For_of _ -> loop w ~recording targets s live

and statements_before w ~recording targets statements live =
  List.fold_left (fun live s -> stmt w ~recording targets s live) live (List.rev statements)

and head_given w ~recording targets (s : statement) ~head ~exit =
  let depth = next_depth targets in
  match s with
  | While { test; body; order = Test_first; labels } ->
      let frame = { labels; is_loop = true; within_loop = true; exit; continue_at = head; depth } in
      expr w ~recording test (Bits.union exit (stmt w ~recording (frame :: targets) body head))
  | While { test; body; order = Test_after; labels } ->
      let at_test = expr w ~recording test (Bits.union exit head) in
      let frame = { labels; is_loop = true; within_loop = true; exit; continue_at = at_test; depth } in
      stmt w ~recording (frame :: targets) body at_test
  | For { labels; test; update; body; _ } ->
      let at_update = match update with Some (Stepped_by wr) -> write_live w ~recording wr head | Some (Evaluated u) -> expr w ~recording u head | None -> head in
      let frame = { labels; is_loop = true; within_loop = true; exit; continue_at = at_update; depth } in
      let body_live = stmt w ~recording (frame :: targets) body at_update in
      (match test with Some t -> expr w ~recording t (Bits.union exit body_live) | None -> body_live)
  | For_of { labels; pattern; body; position; _ } ->
      let frame = { labels; is_loop = true; within_loop = true; exit; continue_at = head; depth } in
      let enclosing = w.iterating in
      w.iterating <- position :: enclosing;
      let body_live = stmt w ~recording (frame :: targets) body head in
      w.iterating <- enclosing;
      let body_live = List.fold_left (fun live (binding, _, _) -> killed w binding live) body_live (Map_forms.pattern_bindings pattern) in
      Bits.union exit body_live
  | _ -> invalid_arg "Liveness: not a loop"

and summed_head w targets (s : statement) ~exit =
  let walked exit =
    let saved = w.lowest in
    w.lowest <- max_int;
    let h = head_given w ~recording:false targets s ~head:(Bits.empty w.count) ~exit in
    let reached = w.lowest in
    w.lowest <- min saved reached;
    (h, reached >= next_depth targets)
  in
  match Statements.find_opt w.summaries s with
  | Some (Some (h0, h1)) -> Bits.union h0 (Bits.inter exit h1)
  | Some None -> fst (walked exit)
  | None -> (
      let h0, is_own0 = walked (Bits.empty w.count) in
      let h1, is_own1 = walked (Bits.full w.count) in
      if is_own0 && is_own1 then begin
        Statements.replace w.summaries s (Some (h0, h1));
        Bits.union h0 (Bits.inter exit h1)
      end
      else begin
        Statements.replace w.summaries s None;
        fst (walked exit)
      end)

and loop w ~recording targets (s : statement) live =
  let head = summed_head w targets s ~exit:live in
  let at_head = if recording then head_given w ~recording:true targets s ~head ~exit:live else head in
  match s with
  | For { init; _ } -> stmt w ~recording targets init at_head
  | For_of { iterable; _ } -> expr w ~recording iterable at_head
  | _ -> at_head

type t = {
  facts : Program_facts.t;
  escapes : Escapes.t;
  answers : Escapes.holder list option array;
  names : string Program_facts.Binding_table.t;
  after : Escapes.holder list Statements.t;
  looped : unit Statements.t;
}

let rec declared add (s : statement) =
  match s with
  | Declare (_, declarators) ->
      List.iter (fun (d : declarator) -> match d.pattern with Leaf (To_name (name, Local { binding; _ }, _)) -> add binding name | _ -> ()) declarators
  | If (_, a, b) -> declared add a; declared add b
  | While { body; _ } -> declared add body
  | For { init; body; _ } -> declared add init; declared add body
  | For_of { pattern; body; _ } ->
      List.iter (fun (binding, name, _) -> add binding name) (Map_forms.pattern_bindings pattern);
      declared add body
  | Block_statement { statements; _ } -> List.iter (declared add) statements
  | Switch { cases; _ } -> List.iter (fun (c : case) -> List.iter (declared add) c.statements) cases
  | Labelled (_, inner) -> declared add inner
  | _ -> ()

let of_program (read : Kava_program.read) (facts : Program_facts.t) (escapes : Escapes.t) : t =
  let answers = Array.make (List.length (Escapes.sites escapes)) None in
  let names = Program_facts.Binding_table.create 64 in
  let after = Statements.create 256 in
  let looped = Statements.create 256 in
  let walked ~parameters statements =
    let index = Program_facts.Binding_table.create 32 in
    let order = ref [] in
    let add binding name =
      if Escapes.is_heap (Program_facts.binding_kind facts binding)
         && not (Program_facts.Binding_table.mem index binding)
      then begin
        Program_facts.Binding_table.replace index binding (Program_facts.Binding_table.length index);
        order := binding :: !order;
        Program_facts.Binding_table.replace names binding name
      end
    in
    List.iter (fun (binding, name) -> add binding name) parameters;
    List.iter (declared add) statements;
    let bindings = Array.of_list (List.rev !order) in
    let w = { facts; escapes; index; count = Array.length bindings; answers; bindings; summaries = Statements.create 16; iterating = []; lowest = max_int; after; looped } in
    ignore (statements_before w ~recording:true [] statements (Bits.empty w.count))
  in
  List.iter
    (fun (f : Program_facts.top_function) ->
      let d = f.definition in
      walked ~parameters:(Long_lists.mapi (fun i (p : parameter_name) -> (Binding.nth d.base i, p.name)) d.parameters.names) d.statements)
    facts.function_order;
  walked ~parameters:[] read.compilers_tree.statements;
  { facts; escapes; answers; names; after; looped }

let live_after t e = match Escapes.site_index t.escapes e with Some n -> t.answers.(n) | None -> None

let live_after_index t n = t.answers.(n)

let subexpressions (e : expression) : expression list =
  let elements items = List.rev (List.fold_left (fun acc el -> match el with Single x | Spread (x, _) -> x :: acc) [] items) in
  match e with
  | Name _ | Number _ | Boolean _ | Text _ | Null | Undefined | Function _ | New _ | Instance _ -> []
  | Written _ -> .
  | Conditional (a, b, c) -> [ a; b; c ]
  | Logical (_, a, b) | Binary { left = a; right = b; _ } -> [ a; b ]
  | Unary { operand; _ } -> [ operand ]
  | Template (_, items, _) -> items
  | Member { receiver; _ } | Optional_member { receiver; _ } -> [ receiver ]
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> [ receiver; key ]
  | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } -> callee :: elements arguments
  | Array_lit (items, _) -> elements items
  | Object_lit (parts, _) -> List.rev (List.fold_left (fun acc part -> match part with Field { value; _ } | Object_spread (value, _) -> value :: acc) [] parts)
  | Chain inner -> [ inner ]
  | Instance_of (a, b, _, _) -> [ a; b ]

let fresh_parts t (whole : expression) : expression list =
  let rec made (e : expression) : expression list option =
    match Escapes.site_at t.escapes e, e with
    | Some { form = Object_literal; _ }, Object_lit (parts, _)
      when List.for_all (function Field _ -> true | Object_spread _ -> false) parts -> all_made e
    | Some { form = Array_literal; _ }, Array_lit (items, _)
      when List.for_all (function Single _ -> true | Spread _ -> false) items -> all_made e
    | Some { form = Text_joined | Templated | Sliced | Joined | Stringified | Remade | Boxed; _ }, _ -> Some [ e ]
    | Some _, _ -> None
    | None, (Number _ | Boolean _ | Text _ | Null | Undefined) -> Some []
    | None, _ -> (
        match Node_kinds.natural t.facts e with
        | Some (Number | Integer | Boolean) -> Some []
        | Some (Text | Array _ | Object _ | Map _ | Set _) | None -> None)
  and all_made e =
    List.fold_left
      (fun found part -> match found, made part with Some f, Some p -> Some (List.rev_append p f) | _ -> None)
      (Some [ e ]) (subexpressions e)
  in
  match made whole with Some parts -> parts | None -> [ whole ]

let write_parts (wr : write) : expression list =
  match wr with
  | Assign { target = To_name _; value; _ } -> [ value ]
  | Assign { target = To_member (receiver, _); value; _ } -> [ receiver; value ]
  | Assign { target = To_index { receiver; key; _ }; value; _ } -> [ receiver; key; value ]
  | Update { target = To_member (receiver, _); _ } -> [ receiver ]
  | Update _ | Destructure _ -> []

let freeable_after t (statement : statement) : (int * bool) list =
  match Statements.find_opt t.after statement with
  | None -> []
  | Some live ->
      let target, whole_value, whole_write =
        match statement with
        | Declare (_, [ { pattern = Leaf (To_name (_, Local { binding; _ }, _)); init = Some value; _ } ]) -> (Some binding, Some value, None)
        | Effect (Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ }) -> (Some binding, Some value, None)
        | Effect (Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine _; _ } as appended) -> (Some binding, None, Some appended)
        | _ -> (None, None, None)
      in
      let roots = match statement with Expression e -> [ e ] | Effect wr -> write_parts wr | Declare (_, ds) -> List.filter_map (fun (d : declarator) -> d.init) ds | _ -> [] in
      let written = match whole_value with Some v when Statements.mem t.looped statement -> fresh_parts t v | Some v -> [ v ] | None -> [] in
      let found = ref [] in
      let judged n ~is_whole =
        let site = Escapes.site_of_index t.escapes n in
        let is_kept_here : bool = match site.outcome with Local | Passed_down -> false | Escapes _ -> true in
        let is_held : bool =
          List.exists
            (fun (h : Escapes.holder) ->
              List.mem h live && not (is_whole && match h, target with Named b, Some x -> Binding.compare b x = 0 | _ -> false))
            (Escapes.holders_of_index t.escapes n)
        in
        found := (n, site.form <> Grown && (not is_kept_here) && not is_held) :: !found
      in
      (match statement with
       | Effect wr -> (
           match Escapes.write_site_index t.escapes wr with
           | Some n -> judged n ~is_whole:(match whole_write with Some appended -> appended == wr | None -> false)
           | None -> ())
       | _ -> ());
      let pending = ref roots in
      while !pending <> [] do
        match !pending with
        | [] -> ()
        | e :: rest ->
            pending := List.rev_append (List.rev (subexpressions e)) rest;
            (match Escapes.site_index t.escapes e with None -> () | Some n -> judged n ~is_whole:(List.memq e written))
      done;
      List.rev !found
