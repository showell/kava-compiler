(* The one-function rule for emitted names (transpiler/provenance.ml): every
   identifier the transpiler writes in a value's place, read or binder,
   goes through Provenance.emit. Each definition below is translated while
   recording, its text parsed by OCaml's own parser (compiler-libs; no
   typing, so no .cmi is needed), and every `Pexp_ident` of a bare name and
   every `Ppat_var` must sit at an offset the table records (operators
   aside, as transpiler/checks/check_names.ml leaves Stdlib's paths). Its own
   executable: compiler-libs' Lexer and Parser would clash with front_end/'s. *)

open Syntax

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let next_id = ref 0

let node shape =
  incr next_id;
  { id = !next_id; roc_kind = "test"; span = None; shape }

let variable name = node (Variable { qualifier = None; base = name })
let call f arguments = node (Call { callee = variable f; arguments })
let set v e = node (Assign { variable = v; assigned = e })
let var v e = node (Var { variable = v; initial = e })
let value e = node (Expression_statement e)
let bind n e = node (Let { pattern = node (Binding n); bound = e })
let block statements = node (Block statements)
let u8 = node (Type_name "U8")

let environment () =
  {
    Translate.refusals = Refusal.collector ();
    types = Checked_types.index [];
    names = (Names.of_renames (Hashtbl.create 4));
    module_name = "M";
    record_aliases = [];
    weights = [ ("return-exception", 1); ("bare-preposition-name", 1); ("keyword-rename", 1) ];
    loop_depth = 0;
    recursion_groups = [];
    imported_aliases = [];
    pairs = [];
    alias_parameters = [];
    is_printer = false;
    declared_unions = [];
    calls_to = [];
    uses_let_star = false;
    cut_over = [];
    cut_over_shapes = Cut_over_shapes.empty;
    equality_declared = [];
    equality_wanted = [];
    structural_types = [];
    builders = String_builders.empty;
    totality = Totality.empty;
    named_arguments = Named_arguments.empty;
    parameter_annotations = [];
    result_annotations = [];
    options = Options.empty;
    faults = Faults.empty;
    counts = Counts.empty;
    current_definition = Translate.fresh_definition_state ();
    roc_can_scopes = None;

  }

(* f = |x| body, its text recorded: `let ` and the definition's text. *)
let recorded_text body =
  let d =
    { definition_span = None; definition_name = "f"; annotation = Some (node (Type_function { parameters = [ u8 ]; result = u8 }));
      definition_value = node (Lambda { parameters = [ node (Binding "x") ]; body }) }
  in
  Provenance.record_while (fun () ->
      match Translate.definition (environment ()) d with
      | Some (notes, text) -> Some (notes ^ "\nlet rec " ^ text)
      | None -> None)

(* The names of [text] in a value's place that the table doesn't record. *)
let unrecorded text =
  let text, entries = Provenance.splice_names text in
  let offsets = List.map (fun (e : Provenance.entry) -> e.offset) entries in
  let missing = ref [] in
  (* Operators (`!`, `:=`, `^`) are Stdlib's, and no Roc name can bind one. *)
  let is_name name = match name.[0] with 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false in
  let at (loc : Location.t) name = if is_name name && not (List.mem loc.loc_start.pos_cnum offsets) then missing := name :: !missing in
  let iterator =
    { Ast_iterator.default_iterator with
      expr =
        (fun sub e ->
          (match e.pexp_desc with Pexp_ident { txt = Lident name; loc } -> at loc name | _ -> ());
          Ast_iterator.default_iterator.expr sub e);
      pat =
        (fun sub p ->
          (match p.ppat_desc with Ppat_var { txt; loc } | Ppat_alias (_, { txt; loc }) -> at loc txt | _ -> ());
          Ast_iterator.default_iterator.pat sub p) }
  in
  iterator.structure iterator (Parse.implementation (Lexing.from_string text));
  List.rev !missing

let every_name_recorded what body =
  match recorded_text body with
  | None -> check (what ^ ": translated") false
  | Some text ->
    let missing = unrecorded text in
    if missing <> [] then Printf.printf "%s: not through Provenance.emit: %s\n" what (String.concat " " missing);
    check (what ^ ": every name recorded") (missing = [])

let ok_err_match ~scrutinee ~ok_binder ~ok_body ~err_body =
  node
    (Match
       { scrutinee;
         branches =
           [ { pattern = node (Tag_pattern { tag = "Ok"; payloads = [ node (Binding ok_binder) ] }); guard = None; body = ok_body };
             { pattern = node (Tag_pattern { tag = "Err"; payloads = [ node (Binding "e") ] }); guard = None; body = err_body } ] })

let () =
  every_name_recorded "a while loop as a local function"
    (block [ var "$y" (variable "x"); node (While { condition = variable "c"; body = block [ set "$y" (call "g" [ variable "$y" ]) ] }); value (variable "$y") ]);
  every_name_recorded "a fold"
    (block
       [ var "$y" (variable "x"); node (For { item = node (Binding "item"); items = variable "xs"; body = block [ set "$y" (variable "item") ] });
         value (variable "$y") ]);
  every_name_recorded "a ref var, `not` and an iteration"
    (block
       [ var "$a" (variable "x");
         value (node (If { condition = node (Not (variable "c")); then_branch = block [ set "$a" (call "g" [ variable "$a" ]); value (variable "x") ]; else_branch = Some (variable "x") }));
         node (For { item = node (Binding "item"); items = variable "xs"; body = block [ value (call "h" [ variable "$a"; variable "item" ]) ] });
         value (variable "$a") ]);
  every_name_recorded "a continuing branch and a return"
    (block
       [ value (ok_err_match ~scrutinee:(variable "r") ~ok_binder:"v" ~ok_body:(call "g" [ variable "v" ]) ~err_body:(node (Return_expression (variable "e"))));
         value (call "h" [ variable "x" ]) ]);
  every_name_recorded "a return inside a loop (the Early_return handler)"
    (block
       [ var "$y" (variable "x");
         node (While { condition = variable "c"; body = block [ value (node (If { condition = variable "d"; then_branch = block [ node (Return (variable "$y")) ]; else_branch = None })); set "$y" (call "g" [ variable "$y" ]) ] });
         value (variable "$y") ]);
  every_name_recorded "a lambda, a guard and a module read"
    (block
       [ bind "k" (node (Lambda { parameters = [ node (Binding "p") ]; body = call "g" [ variable "p" ] }));
         value
           (node
              (Match
                 { scrutinee = variable "x";
                   branches =
                     [ { pattern = node (Binding "v"); guard = Some (variable "c"); body = call "k" [ variable "v" ] };
                       { pattern = node Wildcard; guard = None; body = node (Variable { qualifier = Some "M"; base = "limit" }) } ] })) ]);
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
