(* The transpiler's refusals, each beside an accepted near miss. The trees
   are built by hand here, as the reader would give them. *)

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

(* A node; [line] gives it a one-byte span on that line, for the types. *)
let node ?(line = 0) shape =
  incr next_id;
  let span =
    if line = 0 then None
    else Some { Span.start = { line; column = 1 }; stop = { line; column = 2 } }
  in
  { id = !next_id; roc_kind = "test"; span; shape }

let weights =
  [ ("keyword-rename", 1); ("long-function", 4); ("deep-nesting", 3); ("return-exception", 1);
    ("default-on-missing", 3); ("checked-u64-sub", 2); ("append-in-loop", 2); ("fragment", 8) ]

(* An environment for module M; [types] are `(line, checked type)` pairs. *)
let environment ?(types = []) () =
  let records =
    List.map
      (fun (line, type_text) ->
        {
          Checked_types.category = Checked_types.Expression;
          tag = "test";
          span = Some { Span.start = { line; column = 1 }; stop = { line; column = 2 } };
          type_text;
        })
      types
  in
  {
    Translate.refusals = Refusal.collector ();
    types = Checked_types.index records;
    names = { Names.renames = Hashtbl.create 1 };
    module_name = "M";
    record_aliases = [];
    weights;
    loop_depth = 0;
    has_return = false;
  }

let kinds (environment : Translate.environment) =
  List.map (fun (r : Refusal.t) -> r.kind) (Refusal.all environment.refusals)

let variable name = node (Variable { qualifier = None; base = name })
let u8 = node (Type_name "U8")
let text s = node (String_literal [ Text s ])

(* [kinds] of translating [e] alone. *)
let refused_by e =
  let environment = environment () in
  ignore (Translate.expression environment e);
  kinds environment

let function_definition ?(result = u8) name parameter body =
  {
    definition_span = None;
    definition_name = name;
    annotation = Some (node (Type_function { parameters = [ u8 ]; result }));
    definition_value = node (Lambda { parameters = [ node (Binding parameter) ]; body });
  }

let refused_definition d =
  let environment = environment () in
  ignore (Translate.definition environment d);
  kinds environment

let () =
  (* A value named as generated code's `not`, beside `note`. *)
  let binding name =
    node (Block [ node (Let { pattern = node (Binding name); bound = text "x" }); node (Expression_statement (variable name)) ])
  in
  check "`not` is refused" (refused_by (binding "not") = [ Refusal.Reserved_name "not" ]);
  check "`note` is accepted" (refused_by (binding "note") = []);
  (* A tag spelled as the Return exception, beside Returned. *)
  check "the tag Return is refused" (refused_by (node (Tag "Return")) = [ Refusal.Reserved_name "Return" ]);
  check "the tag Returned is accepted" (refused_by (node (Tag "Returned")) = []);
  (* `var $x` beside a parameter `x`, then beside `var $y`. *)
  let with_var var =
    function_definition "f" "x"
      (node (Block [ node (Var { variable = var; initial = variable "x" }); node (Expression_statement (variable var)) ]))
  in
  check "`var $x` beside `x` is refused" (refused_definition (with_var "$x") = [ Refusal.Var_shadows_name "x" ]);
  check "`var $y` beside `x` is accepted" (refused_definition (with_var "$y") = []);
  (* An empty block, beside a block with a value. *)
  check "an empty block is refused" (refused_by (node (Block [])) = [ Refusal.Empty_block ]);
  check "a block with a value is accepted" (refused_by (node (Block [ node (Expression_statement (node (Tag "True"))) ])) = []);
  (* A self-call in a function with a `return`, beside one without. *)
  let self_call = node (Call { callee = node (Variable { qualifier = Some "M"; base = "f" }); arguments = [ variable "x" ] }) in
  check "a self-call with a `return` is refused"
    (refused_definition (function_definition "f" "x" (node (Block [ node (Return self_call) ])))
    = [ Refusal.Self_call_with_return ]);
  check "a self-call with no `return` is accepted"
    (refused_definition (function_definition "f" "x" (node (Block [ node (Expression_statement self_call) ]))) = []);
  (* `?` in a value, beside `?` in a function. *)
  let value =
    { definition_span = None; definition_name = "v"; annotation = Some u8; definition_value = node (Try_or_return (variable "y")) }
  in
  check "`?` in a value is refused" (refused_definition value = [ Refusal.Return_without_handler ]);
  let try_u8 = node (Type_apply { constructor = "Try"; arguments = [ u8; u8 ] }) in
  let ok_of e = node (Call { callee = node (Tag "Ok"); arguments = [ e ] }) in
  check "`?` in a function is accepted"
    (refused_definition
       (function_definition ~result:try_u8 "g" "x"
          (node (Block [ node (Expression_statement (ok_of (node (Try_or_return (variable "x"))))) ])))
    = []);
  (* `contains` on a list with no library equality, beside a List(U8). *)
  let contains () =
    node (Method_call { receiver = node ~line:5 (Variable { qualifier = None; base = "xs" }); method_name = "contains"; arguments = [ variable "y" ] })
  in
  let refused_with types e =
    let environment = environment ~types () in
    ignore (Translate.expression environment e);
    kinds environment
  in
  check "`contains` on List(Foo) is refused"
    (refused_with [ (5, "List(Foo)") ] (contains ())
    = [ Refusal.No_item_equality (Some (Checked_type.Applied { constructor = "List"; arguments = [ Checked_type.Named "Foo" ] })) ]);
  check "`contains` on List(U8) is accepted" (refused_with [ (5, "List(U8)") ] (contains ()) = []);
  (* A refused operand is reported once, beside the operator's own refusal. *)
  check "a refused operand is reported once"
    (refused_by (node (Binary { operator = Plus; left = node (Block []); right = variable "y" }))
    = [ Refusal.Empty_block; Refusal.Operator_on_type None ]);
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
