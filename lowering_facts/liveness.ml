(* Which holders are live just after each allocation site: the heap-kind
   locals, and each enclosing for-of's hidden iterable, live through its
   whole body whatever its name holds later (the
   wasm design's 5.2, F11; W8's L2): facts only, which L3's frees read (a
   site's previous value may be freed only when no other binding of its
   class is live there). One entry, of_program; one question, live_after.

   A backward pass over each function's structured tree, `_start`'s
   included, with bitsets of the function's own heap-kind bindings (a
   top-level binding is no function's local, so a function never answers
   for it). Expressions are walked in reverse evaluation order (Lower's,
   left to right: lower_expressions' rule).

   Loops, without a fixed-point iteration (F11). A loop's head live set
   is the least solution of H = f(H, E), where E is what is live after the
   loop and f, built of gen and kill sets, distributes over union:
   f(H, E) = G | (H & T) | (E & U). Its least solution is G | (E & U),
   which is f(empty, E): one pass with nothing live at the back edges
   gives the head exactly. A second pass, with the head at the back edges,
   is the one that answers at the sites inside. Since f is G | (E & U) in
   E, two passes with E empty and E full give H0 = G and H1 = G | U, and
   then H(E) = H0 | (E & H1) for any E, with no walk: each loop keeps that
   summary, so an outer loop's passes reuse its inner loops' heads and
   nesting adds no factor. A loop whose body jumps past itself (a
   labelled break or continue to an outer loop) depends on more than E
   and keeps no summary; it is walked each time (none in the corpus is
   nested deeply). Each loop's body is walked three times in all: twice
   for its summary, once to answer. *)

open Ast

(* A set of a function's bindings, by index, 63 a word. *)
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

(* A jump's target: a loop's or a switch's labels, what is live after it
   and (a loop's) at its continue, its depth among the targets, and whether
   it or a target around it is a loop (kept as each is pushed, so a
   statement asks its innermost target, not a scan of them all). *)
type target = { labels : int list; is_loop : bool; within_loop : bool; exit : Bits.t; continue_at : Bits.t; depth : int }

type walk = {
  facts : Program_facts.t;
  escapes : Escapes.t;
  index : int Program_facts.Binding_table.t;  (* the function's heap-kind bindings *)
  count : int;
  answers : Escapes.holder list option array;  (* by site number *)
  bindings : Binding.t array;
  summaries : (Bits.t * Bits.t) option Statements.t;  (* a loop's (H0, H1), or None: no summary *)
  mutable iterating : Lexer.source_position list;  (* the for-ofs whose bodies enclose the walk: each holds its iterable *)
  mutable lowest : int;  (* the shallowest target a jump reached, while a loop's body is walked *)
  after : Escapes.holder list Statements.t;  (* an expression's or a declaration's statement: the holders live after it *)
  looped : unit Statements.t;  (* those of [after] inside a loop, which may run again in one call *)
}

let gen_binding w binding live =
  match Program_facts.Binding_table.find_opt w.index binding with Some i -> Bits.add live i | None -> live

let gen w (e : expression) live = match e with Name (_, Local { binding; _ }, _) -> gen_binding w binding live | _ -> live

let killed w binding live =
  match Program_facts.Binding_table.find_opt w.index binding with Some i -> Bits.remove live i | None -> live

(* The holders [live] names, with the enclosing for-ofs' hidden iterables:
   only the set bits, a word at a time. *)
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

(* The live set before [e], given [live] after it. *)
let rec expr w ~recording (e : expression) live =
  answer w ~recording e live;
  let before_all items live = List.fold_left (fun live x -> expr w ~recording x live) live (List.rev items) in
  let elements items = List.rev (List.fold_left (fun acc el -> match el with Single x | Spread (x, _) -> x :: acc) [] items) in
  match e with
  | Name _ -> gen w e live
  | Number _ | Boolean _ | Text _ | Null | Undefined -> live
  | Assign { target = To_name (_, Local { binding; _ }, _); operator; value; _ } ->
      let after = killed w binding live in
      let after = match operator with Set -> after | Combine _ | Logically _ -> gen_binding w binding after in
      expr w ~recording value after
  | Assign { target = To_name _; value; _ } -> expr w ~recording value live
  | Assign { target = To_member (receiver, _); value; _ } -> expr w ~recording receiver (expr w ~recording value live)
  | Assign { target = To_index { receiver; key; _ }; value; _ } -> before_all [ receiver; key; value ] live
  | Update { target = To_member (receiver, _); _ } -> expr w ~recording receiver live
  | Update _ -> live
  | Conditional (test, yes, no) -> expr w ~recording test (Bits.union (expr w ~recording yes live) (expr w ~recording no live))
  | Logical (_, left, right) -> expr w ~recording left (Bits.union live (expr w ~recording right live))
  | Unary { operand; _ } -> expr w ~recording operand live
  | Binary { left; right; _ } -> before_all [ left; right ] live
  | Template (_, items, _) -> before_all items live
  | Member { receiver; _ } | Optional_member { receiver; _ } -> expr w ~recording receiver live
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> before_all [ receiver; key ] live
  (* `new Array(n).fill(v)`: n, then v (the `new` reads nothing else). *)
  | Call { callee = Member { receiver = New (Name ("Array", Global _, _), [ Single length ], _); key = "fill"; _ }; arguments = [ Single filler ]; _ } ->
      before_all [ length; filler ] live
  | Call { callee = Member { receiver; _ }; arguments; _ } -> before_all (receiver :: elements arguments) live
  | Call { arguments; _ } | Optional_call { arguments; _ } -> before_all (elements arguments) live
  | Array_lit (items, _) -> before_all (elements items) live
  | Object_lit (parts, _) ->
      before_all (List.rev (List.fold_left (fun acc part -> match part with Field { value; _ } | Object_spread (value, _) -> value :: acc) [] parts)) live
  | Chain inner -> expr w ~recording inner live
  | New _ when Map_forms.is_made e -> live
  | Function _ | Destructure _ | New _ | Instance _ | Instance_of _ -> Facts_refusal.refuse "a function value, a destructuring, `new`, a class instance or `instanceof`"

let jump_target targets ~is_continue (label : label option) =
  let rec go = function
    | [] -> invalid_arg "Liveness: a jump with no target"
    | t :: rest -> (
        match label with
        | Some l -> if List.mem l t.labels then t else go rest
        | None -> if t.is_loop || not is_continue then t else go rest)
  in
  go targets

(* The depth a new target takes: one past the innermost's, never a count of
   the list (a nest of loops would count it again at each level). *)
let next_depth targets = match targets with t :: _ -> t.depth + 1 | [] -> 0

let within_loop targets = match targets with t :: _ -> t.within_loop | [] -> false

let rec stmt w ~recording targets (s : statement) live =
  (match s with
   | (Expression _ | Declare _) when recording ->
       Statements.replace w.after s (live_holders w live);
       if within_loop targets then Statements.replace w.looped s ()
   | _ -> ());
  match s with
  | Expression e -> expr w ~recording e live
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

(* A loop's head, given [head] at its back edges and [exit] after it: what
   is live where each pass starts. *)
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
      let at_update = match update with Some u -> expr w ~recording u head | None -> head in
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

(* The head for [exit], from the loop's summary when it has one. *)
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

(* The one entry: every site's answer, each function walked once to answer. *)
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

(* The holders live just after a site: for the plants and the dump only.
   L3 asks freeable_after, never this. *)
let live_after t e = match Escapes.site_index t.escapes e with Some n -> t.answers.(n) | None -> None

(* An expression's subexpressions, in evaluation order. *)
let subexpressions (e : expression) : expression list =
  let elements items = List.rev (List.fold_left (fun acc el -> match el with Single x | Spread (x, _) -> x :: acc) [] items) in
  match e with
  | Name _ | Number _ | Boolean _ | Text _ | Null | Undefined | Function _ | New _ | Instance _ | Destructure _ -> []
  | Assign { target = To_name _; value; _ } -> [ value ]
  | Assign { target = To_member (receiver, _); value; _ } -> [ receiver; value ]
  | Assign { target = To_index { receiver; key; _ }; value; _ } -> [ receiver; key; value ]
  | Update { target = To_member (receiver, _); _ } -> [ receiver ]
  | Update _ -> []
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

(* THE ONE QUESTION L3's loop frees (O2) may ask: for each allocation site
   in [statement]'s own expressions, whether the value that site made on
   its previous run may be freed at the END of [statement]. It takes the
   statement, never a site: right after a site, a previous value may still
   sit in an array being built or on the stack as an earlier operand
   (`const row = [cur, "c" + i]`, `cur = pick(cur, "c" + i)`), and only
   the statement's end has none of those. A site answers true only when
   both hold:
   - its value never escapes its function (Escapes: Local or Passed_down;
     a global, a return, a parameter's contents or an unknown call keeps
     it, and liveness sees none of those: a global a callee reads, say);
   - no holder that may reach its value (Escapes.holders: the bindings of
     its class and of the classes holding it, and for-ofs iterating one)
     is live after the statement, but the binding the statement writes
     when the site is its whole value (`x = site`, `const x = site`,
     `x += ...`) or a part of a whole value made fresh (fresh_parts),
     which holds the new value then, not the previous one.
   A push's growth answers false (the runtime frees what it leaves). An
   expression or declaration statement only; any other answers []. *)
(* The sites a statement's whole value [whole] is made of, whose new
   values, not their previous ones, the binding it writes holds: [whole]
   itself and, when [whole] is a literal every part of which this run of
   the statement makes (a nested literal by the same rule, a new string, a
   value record boxed) or that is no heap value at all, each nested site
   too. Such a value reaches only blocks this run made, so no previous
   value of any of its sites (`g = { a: { x: i }, b: { x: i } }`). One
   part that may name an older block (`g = { a: { x: i }, b: g.b }`, a
   spread) leaves the nested sites to their holders. Asked only inside a
   loop: elsewhere a statement runs once a call, its sites' previous
   values are none, and a free of one would be code that never frees. *)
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
    (* An allow-list: a part of a scalar kind is fresh; any other kind, or
       one Node_kinds doesn't know, may name an older block. *)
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

let freeable_after t (statement : statement) : (expression * bool) list =
  match Statements.find_opt t.after statement with
  | None -> []
  | Some live ->
      let target, whole =
        match statement with
        | Declare (_, [ { pattern = Leaf (To_name (_, Local { binding; _ }, _)); init = Some value; _ } ]) -> (Some binding, Some value)
        | Expression (Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ }) -> (Some binding, Some value)
        | Expression (Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine _; _ } as appended) -> (Some binding, Some appended)
        | _ -> (None, None)
      in
      let roots = match statement with Expression e -> [ e ] | Declare (_, ds) -> List.filter_map (fun (d : declarator) -> d.init) ds | _ -> [] in
      let written = match whole with Some v when Statements.mem t.looped statement -> fresh_parts t v | Some v -> [ v ] | None -> [] in
      let found = ref [] in
      let pending = ref roots in
      while !pending <> [] do
        match !pending with
        | [] -> ()
        | e :: rest ->
            pending := List.rev_append (List.rev (subexpressions e)) rest;
            (match Escapes.site_at t.escapes e with
             | None -> ()
             | Some site ->
                 let is_whole : bool = List.memq e written in
                 let is_kept_here : bool = match site.outcome with Local | Passed_down -> false | Escapes _ -> true in
                 let is_held : bool =
                   List.exists
                     (fun (h : Escapes.holder) ->
                       List.mem h live && not (is_whole && match h, target with Named b, Some x -> Binding.compare b x = 0 | _ -> false))
                     (Escapes.holders t.escapes e)
                 in
                 found := (e, site.form <> Grown && (not is_kept_here) && not is_held) :: !found)
      done;
      List.rev !found

(* The review aid beside Escapes.dump: each site's live bindings, by name. *)
let dump t =
  let b = Buffer.create 4096 in
  List.iteri
    (fun n (s : Escapes.site) ->
      let live =
        match t.answers.(n) with
        | Some holders ->
            String.concat ", "
              (List.rev
                 (List.rev_map
                    (fun (h : Escapes.holder) ->
                      match h with
                      | Named x -> Option.value ~default:"?" (Program_facts.Binding_table.find_opt t.names x)
                      | Iterated at -> Printf.sprintf "the for-of at %d:%d" at.line at.column)
                    holders))
        | None -> "(not reached)"
      in
      Buffer.add_string b (Printf.sprintf "%s %s: live after: %s\n" s.owner (Escapes.form_text s.form) live))
    (Escapes.sites t.escapes);
  Buffer.contents b
