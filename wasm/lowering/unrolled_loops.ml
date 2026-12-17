(* A for-of over an array that holds its literal's items (Constant_arrays)
   written once per item, its name read as that item's literal: the one
   home of the decision (the nibble lane's B). One entry, of_program; one
   question, plan, which Lower's array for-of arm asks first.

     for (const x of a) BODY    a's items [c1; ...; cN]
     ==>  BODY with x = c1; ...; BODY with x = cN

   A for-of is unrolled when (an allow-list):
   - Constant_arrays.walked answers for it (the one home of "a for-of's
     name x, written by nothing but its head, over a bare name a whose
     array keeps its literal's integer items"); it has no labels, and
     1 <= N <= [most_items] (an empty array keeps its loop, whose body's
     traps get their outcome there);
   - its body holds no `break`, `continue` or `return` (a return inside
     an inlined copy is a branch to the copy's end; refused, the stated
     rule), no label, no function (literal or declared), and, in a module
     that frees, nothing the frees' facts answer for: no Escapes site, no
     Scalar_sites binding, no statement Liveness.freeable_after frees at,
     and neither the loop nor any loop in it proved by Pass_reset (Lower's
     copy guard, copy_answered, stops one that slips through);
   - N times the body's size is at most [most_nodes]. A size counts nodes
     as Inlining's do, a call of an inlined function adding that
     function's size where it lands, and every for-of this rule unrolls
     inside it counted N times over, callee first, so nested unrolls
     multiply (8^d) and the bound holds them. Inlining's own bound (77)
     sizes a function before its unrolls; f is unrolled both where it is
     lowered as itself and in each copy, the same decision, by the node.

   Each copy runs the body as the loop's pass would, in order, so its
   output and its traps (text, place and order) are the loop's. Every
   decision a copy's lowering makes about a trap reads the node's facts
   (Range_facts gives x the items' hull, never one copy's item), so each
   copy's outcome is the same; Lower lowers copies 2..N inside the census's
   copy (Trap_census.copy_entered), which holds them to copy 1's.
   Inlining.plan's read_literal and If_conversion's constant_kind read x as
   the copy's literal (Constant_bindings, through Lower's ctx.constants):
   what they choose is code, never an outcome.

   What a copy does not get: a division by x keeps its zero test. The
   division's plan (Narrow_division.planned) reads only a literal divisor
   (Range_facts.divisor_range), and x is a name, so each copy writes the
   test; V8 sees the copy's constant and folds what it can. *)

open Ast
module B = Program_facts.Binding_table

(* The most items an unrolled for-of may have, and the most nodes all its
   copies may hold: nibble's `places` has 6 items, its body (step copied
   in) about 60 nodes. *)
let most_items = 8
let most_nodes = 480

type plan = { name : Binding.t; items : expression list }

(* A for-of's name and array, its plan's key: the name's binding alone,
   no offset. A for-of planned is one Constant_arrays walks, whose name is
   written by nothing but its head, so a name binding belongs to one
   for-of; its array is kept with the plan and checked when it is read. *)
let loop_names (s : statement) : (Binding.t * Binding.t) option =
  match s with
  | For_of { pattern = Leaf (To_name (_, Local { binding = name; _ }, _)); iterable = Name (_, Local { binding = array; _ }, _); _ } -> Some (name, array)
  | _ -> None

type t = { plans : (Binding.t * plan) B.t }  (* by the name's binding: its array and its plan *)

(* Whether [body] holds a form the header refuses (its shape alone). *)
let holds_a_refused_form (body : statement) : bool =
  let found = ref false in
  Tree_nodes.iter
    (function
      | Tree_nodes.A_statement (Break _ | Continue _ | Return _ | Labelled _ | Function_declaration _) | Tree_nodes.An_expression (Function _) -> found := true
      | _ -> ())
    [ body ];
  !found

(* Whether the frees' facts answer anything for the loop [s] or its [body]:
   an Escapes allocation site, a binding Scalar_sites replaces, a
   statement Liveness.freeable_after frees a value at, or a loop
   Pass_reset proves (the loop itself or one inside). Each is a fact
   Lower's copy guard (copy_answered) refuses inside a copy. *)
let holds_a_frees_fact frees (s : statement) (body : statement) : bool =
  match frees with
  | None -> false
  | Some ((escapes : Escapes.t), (liveness : Liveness.t), (passes : Pass_reset.t), (scalars : Scalar_sites.t)) ->
      let found = ref (Pass_reset.is_proved passes s) in
      let binding_answered b = if Scalar_sites.site_of_binding scalars b <> None then found := true in
      Tree_nodes.iter
        (function
          | Tree_nodes.An_expression e -> (
              if Escapes.site_index escapes e <> None then found := true;
              match e with Name (_, Local { binding; _ }, _) -> binding_answered binding | _ -> ())
          | Tree_nodes.A_pattern (Leaf (To_name (_, Local { binding; _ }, _))) -> binding_answered binding
          | Tree_nodes.A_statement inner ->
              if Liveness.freeable_after liveness inner <> [] then found := true;
              (match inner with While _ | For _ | For_of _ -> if Pass_reset.is_proved passes inner then found := true | _ -> ())
          | _ -> ())
        [ body ];
      !found

let of_program ~(arrays : Constant_arrays.t) ~(inlining : Inlining.t) ~frees (statements : statement list) : t =
  let plans = B.create 8 and decided = B.create 8 and function_sizes = B.create 8 in
  (* The plan of for-of [s], decided once. *)
  let rec planned (s : statement) =
    match s, loop_names s, Constant_arrays.walked arrays s with
    | For_of { labels = []; body; _ }, Some (named, array), Some { name; items; _ } -> (
        match B.find_opt decided named with
        | Some answer -> answer
        | None ->
            let answer =
              if List.length items >= 1 && List.length items <= most_items
                 && (not (holds_a_refused_form body))
                 && (not (holds_a_frees_fact frees s body))
                 && List.length items * size [ body ] <= most_nodes
              then Some { name; items }
              else None
            in
            B.replace decided named answer;
            Option.iter (fun p -> B.replace plans named (array, p)) answer;
            answer)
    | _ -> None
  (* [statements]' size where they land: their nodes, each inlined callee's
     size at its call, and each unrolled for-of's body N - 1 more times
     (every for-of inside is met here, so nested ones multiply). *)
  and size (statements : statement list) =
    let n = ref 0 in
    Tree_nodes.iter
      (function
        | Tree_nodes.A_pattern _ -> ()
        | Tree_nodes.An_expression (Call { callee = Name (_, Local { binding; _ }, _); _ } as call) -> (
            incr n;
            (* A loop's site is decided alike in both of its function's
               plans, and its copy is Hot, as are the copies inside it. *)
            match Option.map fst (Inlining.copied_at inlining ~context:Inlining.Hot call) with
            | Some f -> n := !n + function_size binding f
            | None -> ())
        | Tree_nodes.An_expression _ -> incr n
        | Tree_nodes.A_statement (For_of { body; _ } as s) -> (
            incr n;
            match planned s with
            | Some p -> n := !n + ((List.length p.items - 1) * size [ body ])
            | None -> ())
        | Tree_nodes.A_statement _ -> incr n)
      statements;
    !n
  and function_size binding (f : Program_facts.top_function) =
    match B.find_opt function_sizes binding with
    | Some n -> n
    | None -> let n = size f.definition.statements in B.replace function_sizes binding n; n
  in
  Tree_nodes.iter (function Tree_nodes.A_statement (For_of _ as s) -> ignore (planned s) | _ -> ()) statements;
  { plans }

(* The plan of for-of [s] when it is unrolled, else None. *)
let plan t (s : statement) =
  match loop_names s with
  | Some (name, array) -> (
      match B.find_opt t.plans name with
      | Some (planned_array, p) when Binding.compare planned_array array = 0 -> Some p
      | Some _ | None -> None)
  | None -> None
