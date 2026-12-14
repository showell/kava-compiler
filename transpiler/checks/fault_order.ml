(* The fault order check (docs/PLAN.md, pass 4): the transpiler's output
   held to Roc's order of evaluation for faults, read from the build's
   typed trees alone, never from the transpiler's own model (totality.ml).

   Roc evaluates operands left to right and stops at the first Err; the
   raising form (transpiler/faults.ml) turns an Err into `raise (Fault e)`.
   OCaml leaves the order of some constructs' parts unspecified (right to
   left in practice), so where two parts may raise, the first Fault OCaml
   raises may not be Roc's first Err. The rule: no construct whose
   evaluation order is unspecified holds two or more parts that may raise
   Fault. Those constructs are an application's function and arguments
   (operators included, but not `&&` and `||`, which are ordered), a
   tuple, a constructor of several arguments (a list's `::` too), a record
   (its fields and the `{ e with ... }` base) and an array. A let-bound
   sequence (`let x = ... in`) is the ordered form, and allowed.

   What may raise Fault, from the output: a `Fault` constructor (only
   ever raised); a read of a function that raises Fault when called (a
   top-level or local let-bound function whose body may raise, decided as a
   fixed point over every module of the run, so `or_fault` and the raising
   functions are found by what they do, not by a label); a function passed
   as an application argument whose body may raise (the callee may call
   it). A function made but not passed raises nothing; a `match` with an
   `exception Fault` case, or a `try` with a Fault handler, catches its
   scrutinee's or body's Faults. *)

open Typedtree

let is_fault (cd : Types.constructor_description) : bool =
  cd.cstr_name = "Fault" && match cd.cstr_tag with Cstr_extension _ -> true | _ -> false

(* Whether a pattern catches a Fault: `exception Fault _`, or an exception
   case of any exception. *)
let rec catches_fault : type k. k general_pattern -> bool =
 fun p ->
  match p.pat_desc with
  | Tpat_exception inner -> (
    match inner.pat_desc with
    | Tpat_construct (_, cd, _, _) -> is_fault cd
    | Tpat_any | Tpat_var _ -> true
    | _ -> catches_fault inner)
  | Tpat_construct (_, cd, _, _) -> is_fault cd
  | Tpat_any | Tpat_var _ -> true
  | Tpat_alias (inner, _, _) -> catches_fault inner
  | Tpat_or (a, b, _) -> catches_fault a || catches_fault b
  | Tpat_value v -> catches_fault (v :> value general_pattern)
  | _ -> false

(* The functions known to raise Fault when called: local and top-level
   idents of every module, and other modules' exports by (unit, name). *)
type raising = { idents : (Ident.t, unit) Hashtbl.t; exports : (string * string, unit) Hashtbl.t }

let path_raises raising (path : Path.t) : bool =
  match path with
  | Pident id -> Hashtbl.mem raising.idents id
  | Pdot (Pident unit, name) -> Hashtbl.mem raising.exports (Ident.name unit, name)
  | _ -> false

(* Whether evaluating [e] may raise Fault. With [called], [e] is a function
   being called: its body counts. *)
let may_raise ?(called = false) raising (e : expression) : bool =
  let found = ref false in
  let rec iterator =
    { Tast_iterator.default_iterator with
      expr =
        (fun sub x ->
          match x.exp_desc with
          | Texp_construct (_, cd, _) when is_fault cd -> found := true
          | Texp_ident (path, _, _) when path_raises raising path -> found := true
          | Texp_function _ when not (called && x == e) -> ()
          | Texp_apply (f, arguments) ->
            sub.expr sub f;
            List.iter
              (fun (_, a) ->
                match a with
                | Some ({ exp_desc = Texp_function _; _ } as lambda) -> if may_raise_called lambda then found := true
                | Some a -> sub.expr sub a
                | None -> ())
              arguments
          | Texp_match (scrutinee, cases, _) ->
            if not (List.exists (fun (c : computation case) -> catches_fault c.c_lhs) cases) then sub.expr sub scrutinee;
            List.iter
              (fun (c : computation case) ->
                Option.iter (sub.expr sub) c.c_guard;
                sub.expr sub c.c_rhs)
              cases
          | Texp_try (body, handlers) ->
            if not (List.exists (fun (c : value case) -> catches_fault c.c_lhs) handlers) then sub.expr sub body;
            List.iter (fun (c : value case) -> sub.expr sub c.c_rhs) handlers
          | _ -> Tast_iterator.default_iterator.expr sub x) }
  and may_raise_called lambda =
    let saved = !found in
    found := false;
    (* A passed function's body: everything under it counts. *)
    let body_iterator =
      { iterator with
        expr =
          (fun sub x ->
            match x.exp_desc with
            | Texp_function _ -> Tast_iterator.default_iterator.expr sub x
            | _ -> iterator.expr sub x) }
    in
    body_iterator.expr body_iterator lambda;
    let result = !found in
    found := saved || result;
    result
  in
  if called then (
    match e.exp_desc with
    | Texp_function _ -> ignore (may_raise_called e)
    | _ -> iterator.expr iterator e)
  else iterator.expr iterator e;
  !found

(* Every let-bound function of the structures, with its ident and its
   module's unit name (for the top-level ones' exports). *)
let functions (units : (string * structure) list) =
  let found = ref [] in
  List.iter
    (fun (unit, structure) ->
      let top = Hashtbl.create 64 in
      List.iter
        (fun item -> match item.str_desc with Tstr_value (_, bindings) -> List.iter (fun vb -> match vb.vb_pat.pat_desc with Tpat_var (id, _) -> Hashtbl.replace top id () | _ -> ()) bindings | _ -> ())
        structure.str_items;
      let binding (vb : value_binding) =
        match (vb.vb_pat.pat_desc, vb.vb_expr.exp_desc) with
        | Tpat_var (id, name), Texp_function _ -> found := (unit, id, name.txt, Hashtbl.mem top id, vb.vb_expr) :: !found
        | _ -> ()
      in
      let iterator = { Tast_iterator.default_iterator with value_binding = (fun sub vb -> binding vb; Tast_iterator.default_iterator.value_binding sub vb) } in
      iterator.structure iterator structure)
    units;
  !found

(* The functions that raise Fault when called, as a fixed point. *)
let raising_functions units =
  let raising = { idents = Hashtbl.create 64; exports = Hashtbl.create 64 } in
  let all = functions units in
  let rec settle () =
    let grew = ref false in
    List.iter
      (fun (unit, id, name, top, lambda) ->
        if (not (Hashtbl.mem raising.idents id)) && may_raise ~called:true raising lambda then begin
          Hashtbl.replace raising.idents id ();
          if top then Hashtbl.replace raising.exports (unit, name) ();
          grew := true
        end)
      all;
    if !grew then settle ()
  in
  settle ();
  raising

let place (l : Location.t) = Printf.sprintf "%s:%d:%d" (Filename.basename l.loc_start.pos_fname) l.loc_start.pos_lnum (l.loc_start.pos_cnum - l.loc_start.pos_bol + 1)

(* The ordered operators: their parts' order is specified. *)
let ordered_operator (f : expression) : bool =
  match f.exp_desc with
  | Texp_ident (path, _, _) -> List.mem (Path.name path) [ "Stdlib.&&"; "Stdlib.||"; "Stdlib.&"; "Stdlib.or" ]
  | _ -> false

(* The constructs of [structure] whose parts' order is unspecified and that
   hold two or more parts that may raise Fault: each a failure line. Also
   the count of such constructs checked. *)
let unordered raising (structure : structure) =
  let checked = ref 0 and failures = ref [] in
  let parts (x : expression) =
    match x.exp_desc with
    | Texp_apply (f, arguments) when not (ordered_operator f) ->
      Some ((match f.exp_desc with Texp_ident _ -> [] | _ -> [ f ]) @ List.filter_map snd arguments)
    | Texp_tuple items | Texp_array items -> Some items
    | Texp_construct (_, _, (_ :: _ :: _ as arguments)) -> Some arguments
    | Texp_record { fields; extended_expression; _ } ->
      Some
        (Option.to_list extended_expression
        @ List.filter_map (fun (_, d) -> match d with Overridden (_, e) -> Some e | Kept _ -> None) (Array.to_list fields))
    | _ -> None
  in
  let iterator =
    { Tast_iterator.default_iterator with
      expr =
        (fun sub x ->
          (match parts x with
           | Some operands ->
             incr checked;
             let raising_parts = List.filter (fun operand -> may_raise raising operand) operands in
             if List.length raising_parts >= 2 then
               failures :=
                 Printf.sprintf "%s: %d parts that may raise Fault in a construct whose order OCaml leaves unspecified (the first at %s): Roc's first Err may not be the Fault raised"
                   (place x.exp_loc) (List.length raising_parts) (place (List.hd raising_parts).exp_loc)
                 :: !failures
           | None -> ());
          Tast_iterator.default_iterator.expr sub x) }
  in
  iterator.structure iterator structure;
  (!checked, List.rev !failures)
