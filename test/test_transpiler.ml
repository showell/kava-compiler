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
    ("default-on-missing", 3); ("checked-u64-sub", 2); ("append-in-loop", 2); ("fragment", 8); ("unit-as-data", 2); ("bare-preposition-name", 1); ("record-as-named-arguments", 2); ("unread-field", 2); ("dec-as-int", 2); ("duplicate-shape", 2); ("string-builder-declined", 3); ("anonymous-union-type", 2); ("quadratic-string-build", 3) ]

(* An environment for module M; [types] are `(line, checked type)` pairs. *)
let environment ?(types = []) ?(groups = []) ?roc_can_scopes () =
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
    names =
      (let renames = Hashtbl.create 4 in
       Hashtbl.replace renames "List.find_first.NotFound" "No_match";
       Hashtbl.replace renames "Str.split_first.NotFound" "No_delimiter";
       (Names.of_renames renames));
    module_name = "M";
    record_aliases = [];
    weights;
    loop_depth = 0;
    recursion_groups = groups;
    imported_aliases = [];
    pairs = [ [ "mantissa"; "exponent" ] ];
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
    roc_can_scopes;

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

let refused_definition ?groups d =
  let environment = environment ?groups () in
  ignore (Translate.definition environment d);
  kinds environment

(* The text an expression translates to. A refusal fails a check of its
   own (and gives ""), so a check that a text lacks something can't pass
   on a refusal. *)
let text_of ?(types = []) e =
  match Translate.expression (environment ~types ()) e with
  | Some text -> text
  | None ->
    check "an expression a test translates is translated, not refused" false;
    ""

let contains_text haystack needle =
  let n = String.length needle in
  let rec from i = i + n <= String.length haystack && (String.sub haystack i n = needle || from (i + 1)) in
  from 0

let () =
  (* A value bound and read. *)
  let binding name =
    node (Block [ node (Let { pattern = node (Binding name); bound = text "x" }); node (Expression_statement (variable name)) ])
  in
  (* A tag spelled as the Early_return exception, beside Ast's Return. *)
  check "the tag Early_return is refused" (refused_by (node (Tag "Early_return")) = [ Refusal.Reserved_name "Early_return" ]);
  check "the tag Return is accepted" (refused_by (node (Tag "Return")) = []);
  check "the tag None, which the text writes for an option, is refused" (refused_by (node (Tag "None")) = [ Refusal.Reserved_name "None" ]);
  check "the tag Nothing is accepted" (refused_by (node (Tag "Nothing")) = []);
  (* A pattern binding a var's `$` name is refused by name, not left to OCaml. *)
  let lambda_of name = node (Lambda { parameters = [ node (Binding name) ]; body = variable "x" }) in
  check "a lambda parameter `$n` is refused" (List.mem (Refusal.Var_in_pattern "$n") (refused_by (lambda_of "$n")));
  check "a parameter `n` is not" (refused_by (lambda_of "n") = []);
  let branch_binding name = node (Match { scrutinee = variable "x"; branches = [ { pattern = node (Binding name); guard = None; body = variable "x" } ] }) in
  check "a branch binding `$n` is refused" (List.mem (Refusal.Var_in_pattern "$n") (refused_by (branch_binding "$n")));
  check "one binding `n` is not" (refused_by (branch_binding "n") = []);
  (* `var $x` beside a parameter `x`, then beside `var $y`. *)
  let with_var var =
    function_definition "f" "x"
      (node
         (Block
            [ node (Var { variable = var; initial = variable "x" });
              (* Assigned inside an `if`, so it stays a `ref` and the strict check applies. *)
              node (Expression_statement (node (If { condition = node (Tag "True"); then_branch = node (Block [ node (Assign { variable = var; assigned = variable "x" }) ]); else_branch = None })));
              node (Expression_statement (variable var)) ]))
  in
  check "`var $y` beside `x` is accepted" (refused_definition (with_var "$y") = []);
  (* The same checks for a value definition, which is no lambda. *)
  let value_with_var var =
    { definition_span = None; definition_name = "v"; annotation = None;
      definition_value =
        node
          (Block
             [ node (Let { pattern = node (Binding "x"); bound = variable "a" });
               node (Var { variable = var; initial = variable "x" });
               node (Expression_statement (node (If { condition = node (Tag "True"); then_branch = node (Block [ node (Assign { variable = var; assigned = variable "x" }) ]); else_branch = None })));
               node (Expression_statement (variable var)) ]) }
  in
  check "a value: `var $y` beside `x` is not" (refused_definition (value_with_var "$y") = []);
  (* Vars in a lambda: f = |x| { [var $n = x;] g = |y| <lambda body>; g(x) }. *)
  let with_lambda ?(outer_var = false) lambda_body =
    function_definition "f" "x"
      (node
         (Block
            ((if outer_var then [ node (Var { variable = "$n"; initial = variable "x" }) ] else [])
            @ [ node (Let { pattern = node (Binding "g"); bound = node (Lambda { parameters = [ node (Binding "y") ]; body = lambda_body }) });
                node (Expression_statement (node (Call { callee = variable "g"; arguments = [ variable "x" ] }))) ])))
  in
  let own_var =
    node
      (Block
         [ node (Var { variable = "$m"; initial = variable "y" });
           node (Expression_statement (node (If { condition = node (Tag "True"); then_branch = node (Block [ node (Assign { variable = "$m"; assigned = variable "y" }) ]); else_branch = None })));
           node (Expression_statement (variable "$m")) ])
  in
  check "a lambda that declares, assigns and reads its own var is translated" (refused_definition (with_lambda own_var) = []);
  check "a lambda that reads a var declared outside it is refused (Var_capture)"
    (List.mem Refusal.Var_capture (refused_definition (with_lambda ~outer_var:true (variable "$n"))));
  check "a lambda that assigns a var declared outside it is refused (Var_capture)"
    (List.mem Refusal.Var_capture
       (refused_definition (with_lambda ~outer_var:true (node (Block [ node (Assign { variable = "$n"; assigned = variable "y" }); node (Expression_statement (variable "y")) ])))));
  check "near miss: a lambda's own var under an outer var's name is refused as shadowing, not captured"
    (let kinds =
       refused_definition
         (with_lambda ~outer_var:true (node (Block [ node (Var { variable = "$n"; initial = variable "y" }); node (Expression_statement (variable "$n")) ])))
     in
     List.mem (Refusal.Var_shadows_var "$n") kinds && not (List.mem Refusal.Var_capture kinds));
  (* A var renamed (port/names.txt) onto a name the function uses as a plain
     one: f = |x| { count = x; var $n = x; h($n); $n = g(count); $n }. *)
  let renamed_onto target =
    let environment = environment () in
    Hashtbl.replace environment.names.Names.renames "M.f:$n" target;
    let body =
      node
        (Block
           [ node (Let { pattern = node (Binding "count"); bound = variable "x" });
             node (Var { variable = "$n"; initial = variable "x" });
             node (Expression_statement (node (Call { callee = variable "h"; arguments = [ variable "$n" ] })));
             node (Assign { variable = "$n"; assigned = node (Call { callee = variable "g"; arguments = [ variable "count" ] }) });
             node (Expression_statement (variable "$n")) ])
    in
    ignore (Translate.definition environment (function_definition "f" "x" body));
    kinds environment
  in
  check "renamed onto a free name: translated" (renamed_onto "total" = []);
  (* Nothing of one definition carries to the next: f renames $n to count,
     then the value w = { count = a; var $n = b; h($n); $n = g(count); $n }
     in the same environment keeps its own $n. *)
  check "a value after a function with a var rename: its var is its own"
    (let environment = environment () in
     Hashtbl.replace environment.names.Names.renames "M.f:$n" "count";
     let f_body =
       node (Block [ node (Var { variable = "$n"; initial = variable "x" }); node (Assign { variable = "$n"; assigned = node (Call { callee = variable "g"; arguments = [ variable "$n" ] }) }); node (Expression_statement (variable "$n")) ])
     in
     ignore (Translate.definition environment (function_definition "f" "x" f_body));
     let w =
       { definition_span = None; definition_name = "w"; annotation = None;
         definition_value =
           node
             (Block
                [ node (Let { pattern = node (Binding "count"); bound = variable "a" });
                  node (Var { variable = "$n"; initial = variable "b" });
                  node (Expression_statement (node (Call { callee = variable "h"; arguments = [ variable "$n" ] })));
                  node (Assign { variable = "$n"; assigned = node (Call { callee = variable "g"; arguments = [ variable "count" ] }) });
                  node (Expression_statement (variable "$n")) ]) }
     in
     match Translate.definition environment w with
     | Some (_, text) -> kinds environment = [] && contains_text text "let n = (g (count))" && not (contains_text text "let count = (g")
     | None -> false);
  check "and a value does not read the function's annotation types"
    (let environment = environment () in
     ignore (Translate.definition environment (function_definition ~result:(node (Type_name "Ast.Where")) "f" "x" (variable "x")));
     let after_function = environment.current_definition.annotation_types in
     ignore (Translate.definition environment { definition_span = None; definition_name = "w"; annotation = None; definition_value = variable "a" });
     List.mem "Ast.Where" after_function && environment.current_definition.annotation_types = []);
  (* v = { var $n = x; ({ $n = y; var $n = c; $n }, $n) }: Roc gives (c, y). *)
  let value_shadowing inner_var =
    { definition_span = None; definition_name = "v"; annotation = None;
      definition_value =
        node
          (Block
             [ node (Var { variable = "$n"; initial = variable "x" });
               node
                 (Expression_statement
                    (node
                       (Tuple
                          [ node
                              (Block
                                 ([ node (Assign { variable = "$n"; assigned = variable "y" }) ]
                                 @ (if inner_var then [ node (Var { variable = "$n"; initial = variable "c" }) ] else [])
                                 @ [ node (Expression_statement (variable "$n")) ]));
                            variable "$n" ]))) ]) }
  in
  check "a value whose var shadows a var: refused" (List.mem (Refusal.Var_shadows_var "$n") (refused_definition (value_shadowing true)));
  check "the same with no inner var: translated, the outer var assigned"
    (let environment = environment () in
     match Translate.definition environment (value_shadowing false) with
     | Some (_, text) -> kinds environment = [] && contains_text text "n := y"
     | None -> false);
  (* An empty block, beside a block with a value. *)
  check "an empty block is refused" (refused_by (node (Block [])) = [ Refusal.Empty_block ]);
  check "a block with a value is accepted" (refused_by (node (Block [ node (Expression_statement (node (Tag "True"))) ])) = []);
  (* A self-call in a function with a `return`, beside one without. *)
  let self_call = node (Call { callee = node (Variable { qualifier = Some "M"; base = "f" }); arguments = [ variable "x" ] }) in
  let in_loop statement = node (For { item = node (Binding "item"); items = variable "xs"; body = node (Block [ statement ]) }) in
  check "a self-call with a `return` in a loop is refused"
    (refused_definition (function_definition "f" "x" (node (Block [ in_loop (node (Return self_call)); node (Expression_statement self_call) ])))
    = [ Refusal.Self_call_with_return ]);
  check "a self-call with a `return` outside any loop is accepted, with no exception"
    (refused_definition (function_definition "f" "x" (node (Block [ node (Return self_call) ]))) = []
    && not
         (contains_text
            (match Translate.definition (environment ()) (function_definition "f" "x" (node (Block [ node (Return self_call) ]))) with
             | Some (_, text) -> text
             | None -> "")
            "Early_return"));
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
  (* List.sum by its items' own plus (translate.ml's summed_items), beside
     an item type the library has no plus for. *)
  let sum () = node (Method_call { receiver = node ~line:5 (Variable { qualifier = None; base = "xs" }); method_name = "sum"; arguments = [] }) in
  let sum_call () =
    node (Call { callee = node (Variable { qualifier = Some "List"; base = "sum" }); arguments = [ node ~line:5 (Variable { qualifier = None; base = "xs" }) ] })
  in
  check "xs.sum() of List(I64) adds with I64's plus, signed"
    (contains_text (text_of ~types:[ (5, "List(I64)") ] (sum ())) "Rlist.sum ~plus:I64.plus ~zero:0 ");
  check "near miss: of List(U64), U64's" (contains_text (text_of ~types:[ (5, "List(U64)") ] (sum ())) "Rlist.sum ~plus:U64.plus ~zero:0 ");
  check "of List(U8), U8's, which crashes past 255" (contains_text (text_of ~types:[ (5, "List(U8)") ] (sum ())) "Rlist.sum ~plus:U8.plus ~zero:0 ");
  check "of List(F64), F64's from 0." (contains_text (text_of ~types:[ (5, "List(F64)") ] (sum ())) "Rlist.sum ~plus:F64.plus ~zero:0. ");
  check "List.sum(xs) is the same as xs.sum()" (contains_text (text_of ~types:[ (5, "List(I64)") ] (sum_call ())) "Rlist.sum ~plus:I64.plus ~zero:0 ");
  let list_of item = Some (Checked_type.Applied { constructor = "List"; arguments = [ Checked_type.Named item ] }) in
  check "near miss: xs.sum() of List(I32) is refused (no I32.plus)" (refused_with [ (5, "List(I32)") ] (sum ()) = [ Refusal.No_item_sum (list_of "I32") ]);
  check "near miss: nor of List(Dec)" (refused_with [ (5, "List(Dec)") ] (sum ()) = [ Refusal.No_item_sum (list_of "Dec") ]);
  check "near miss: List.sum(xs) of List(I32) is refused too" (refused_with [ (5, "List(I32)") ] (sum_call ()) = [ Refusal.No_item_sum (list_of "I32") ]);
  check "near miss: List.sum of an untyped list is refused" (refused_with [] (sum_call ()) = [ Refusal.No_item_sum None ]);
  (* A refused operand is reported once, beside the operator's own refusal. *)
  check "a refused operand is reported once"
    (refused_by (node (Binary { operator = Plus; left = node (Block []); right = variable "y" }))
    = [ Refusal.Empty_block; Refusal.Operator_on_type None ]);
  (* A declared tag union with Try's or generated code's tags, beside one without. *)
  let union_refusals tag =
    let environment = environment () in
    ignore (Translate.type_text environment (node (Type_tag_union [ { tag_name = tag; payload_types = [] } ])));
    kinds environment
  in
  List.iter
    (fun tag -> check ("a declared tag " ^ tag ^ " is refused") (union_refusals tag = [ Refusal.Reserved_name tag ]))
    [ "Ok"; "Err"; "Error"; "Early_return" ];
  check "a declared tag Okay is accepted" (union_refusals "Okay" = []);
  check "Try's Ok and Err still translate"
    (refused_by (node (Call { callee = node (Tag "Ok"); arguments = [ variable "x" ] })) = []
    && refused_by (node (Call { callee = node (Tag "Err"); arguments = [ variable "x" ] })) = []);
  (* A mutual call from a function with a `return`, beside a call out of the group. *)
  let calling callee =
    function_definition "f" "x"
      (node
         (Block
            [ node (For { item = node (Binding "item"); items = variable "xs";
                          body = node (Block [ node (Return (node (Call { callee = node (Variable { qualifier = Some "M"; base = callee }); arguments = [ variable "x" ] }))) ]) });
              (* The value: the same call, in tail position. *)
              node (Expression_statement (node (Call { callee = node (Variable { qualifier = Some "M"; base = callee }); arguments = [ variable "x" ] }))) ]))
  in
  check "a mutual call with a `return` in a loop is refused"
    (refused_definition ~groups:[ [ "f"; "g" ] ] (calling "g") = [ Refusal.Self_call_with_return ]);
  check "a call out of the group with a `return` in a loop is accepted"
    (refused_definition ~groups:[ [ "h" ]; [ "f" ] ] (calling "h") = []);
  (* A bad escape in an interpolated string is reported once. *)
  let interpolated = node (String_literal [ Text "a\\q"; Interpolation (node (Block [])) ]) in
  check "a bad escape beside a refused interpolation: each once"
    (List.sort compare (refused_by interpolated)
    = List.sort compare [ Refusal.String_escape; Refusal.Empty_block; Refusal.Interpolation_of_type None ]);
  (* NotFound inside a builtin's Err, named for the builtin. *)
  let match_on scrutinee =
    node
      (Match
         {
           scrutinee;
           branches =
             [ { pattern = node (Tag_pattern { tag = "Ok"; payloads = [ node (Binding "v") ] }); guard = None; body = variable "v" };
               { guard = None; pattern = node (Tag_pattern { tag = "Err"; payloads = [ node (Tag_pattern { tag = "NotFound"; payloads = [] }) ] });
                 body = text "none" } ];
         })
  in
  let find_first =
    node (Method_call { receiver = node ~line:7 (Variable { qualifier = None; base = "xs" }); method_name = "find_first"; arguments = [ variable "p" ] })
  in
  let split_first =
    node (Call { callee = node (Variable { qualifier = Some "Str"; base = "split_first" }); arguments = [ variable "s"; text "e" ] })
  in
  check "find_first's NotFound is No_match" (contains_text (text_of ~types:[ (7, "List(Str)") ] (match_on find_first)) "Error (No_match)");
  check "split_first's NotFound is No_delimiter" (contains_text (text_of (match_on split_first)) "Error (No_delimiter)");
  (* long-function marks a long function, never long data. *)
  let span lines = Some { Span.start = { line = 1; column = 1 }; stop = { line = lines; column = 2 } } in
  let notes d = match Translate.definition (environment ()) d with Some (notes, _) -> notes | None -> "refused" in
  let long_data =
    { definition_span = span 60; definition_name = "table"; annotation = Some (node (Type_name "Bool")); definition_value = node (Tag "True") }
  in
  check "long data gets no long-function marker" (not (contains_text (notes long_data) "long-function"));
  check "a long function gets the long-function marker"
    (contains_text (notes { (function_definition "f" "x" (variable "x")) with definition_span = span 60 }) "long-function");
  (* `effect` is a keyword; `effects` is not. *)
  check "`effect` becomes effect_ with a marker"
    (let t = text_of (binding "effect") in contains_text t "let effect_ =" && contains_text t "keyword-rename");
  check "`effects` stays as it is" (contains_text (text_of (binding "effects")) "let effects =");
  (* A declared record's field name goes through the names table. *)
  let record_text =
    Translate.type_text (environment ())
      (node (Type_record [ { field_name = "end"; field_type = u8 }; { field_name = "at"; field_type = u8 } ]))
  in
  check "a record field `end` is declared end_" (record_text = Some "{ end_ : int; at : int }");
  (* Milestone 4's rules, each beside a near miss. *)
  let type_of t = Translate.type_text (environment ()) t in
  check "Box(U8) is int" (type_of (node (Type_apply { constructor = "Box"; arguments = [ u8 ] })) = Some "int");
  check "Boxes(U8) is refused"
    (let environment = environment () in
     ignore (Translate.type_text environment (node (Type_apply { constructor = "Boxes"; arguments = [ u8 ] })));
     kinds environment = [ Refusal.Unknown_type "Boxes" ]);
  check "a type variable is 'a" (type_of (node (Type_variable "a")) = Some "'a");
  check "M.At(U8) is int at" (type_of (node (Type_apply { constructor = "M.At"; arguments = [ u8 ] })) = Some "int at");
  check "Other.Pair(U8, U8) is (int, int) Other.pair"
    (type_of (node (Type_apply { constructor = "Other.Pair"; arguments = [ u8; u8 ] })) = Some "(int, int) Other.pair");
  let generic parameters =
    Translate.type_declaration (environment ())
      { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "At"; type_parameters = parameters;
        definition = node (Type_record [ { field_name = "printed"; field_type = node (Type_variable "a") } ]) }
  in
  (* `at` alone is a preposition, so the declaration carries that marker too. *)
  let without_marker = function
    | Some text -> (match String.index_opt text '\n' with Some _ -> Some (List.nth (String.split_on_char '\n' text) 0 ^ List.nth (String.split_on_char '\n' text) 2) | None -> Some text)
    | None -> None
  in
  check "At(a) is 'a at" (without_marker (generic [ "a" ]) = Some "'a at = { printed : 'a }");
  check "At(a, b) is ('a, 'b) at" (without_marker (generic [ "a"; "b" ]) = Some "('a, 'b) at = { printed : 'a }");
  let negate type_text = text_of ~types:[ (9, type_text) ] (node (Negate (node ~line:9 (Variable { qualifier = None; base = "n" })))) in
  check "-n on an I64 is I64.negate" (negate "I64" = "(I64.negate (n))");
  let divided operator type_text =
    let operand line = node ~line (Variable { qualifier = None; base = (if line = 9 then "a" else "b") }) in
    text_of ~types:[ (9, type_text); (10, type_text) ] (node (Binary { operator; left = operand 9; right = operand 10 }))
  in
  check "a / b on F64 is F64.div_by" (divided Divide "F64" = "(F64.div_by (a) (b))");
  check "a // b on U64 is U64.div_trunc_by" (divided Divide_truncated "U64" = "(U64.div_trunc_by (a) (b))");
  check "near miss: a / b on Str is refused"
    (let environment = environment ~types:[ (9, "Str"); (10, "Str") ] () in
     ignore (Translate.expression environment (node (Binary { operator = Divide; left = node ~line:9 (Variable { qualifier = None; base = "a" }); right = node ~line:10 (Variable { qualifier = None; base = "b" }) })));
     kinds environment = [ Refusal.Operator_on_type (Some (Checked_type.Named "Str")) ]);
  check "a == b on Bool is Bool.equal" (divided Equal "Bool" = "(Bool.equal (a) (b))");
  check "and a != b on Bool its negation" (divided Not_equal "Bool" = "not (Bool.equal (a) (b))");
  check "a == b on List(U8) is Rlist.equal by U8.is_eq" (divided Equal "List(U8)" = "((Rlist.equal ~eq:U8.is_eq) (a) (b))");
  check "and a != b on List(U8) its negation" (divided Not_equal "List(U8)" = "not ((Rlist.equal ~eq:U8.is_eq) (a) (b))");
  check "near miss: a == b on List(F32) is refused (F32 has methods, no is_eq)"
    (let environment = environment ~types:[ (9, "List(F32)"); (10, "List(F32)") ] () in
     ignore (Translate.expression environment (node (Binary { operator = Equal; left = node ~line:9 (Variable { qualifier = None; base = "a" }); right = node ~line:10 (Variable { qualifier = None; base = "b" }) })));
     match kinds environment with [ Refusal.Operator_on_type _ ] -> true | _ -> false);
  check "near miss: a == b on a List of a type with no library equality is refused"
    (let environment = environment ~types:[ (9, "List(Thing)"); (10, "List(Thing)") ] () in
     ignore (Translate.expression environment (node (Binary { operator = Equal; left = node ~line:9 (Variable { qualifier = None; base = "a" }); right = node ~line:10 (Variable { qualifier = None; base = "b" }) })));
     match kinds environment with [ Refusal.Operator_on_type _ ] -> true | _ -> false);
  check "near miss: a < b on Bool is refused"
    (let environment = environment ~types:[ (9, "Bool"); (10, "Bool") ] () in
     ignore (Translate.expression environment (node (Binary { operator = Less; left = node ~line:9 (Variable { qualifier = None; base = "a" }); right = node ~line:10 (Variable { qualifier = None; base = "b" }) })));
     kinds environment = [ Refusal.Operator_on_type (Some (Checked_type.Named "Bool")) ]);
  check "-n on a U64 is refused"
    (let environment = environment ~types:[ (9, "U64") ] () in
     ignore (Translate.expression environment (node (Negate (node ~line:9 (Variable { qualifier = None; base = "n" })))));
     kinds environment = [ Refusal.Operator_on_type (Some (Checked_type.Named "U64")) ]);
  let inline_pattern =
    node (Tag_pattern { tag = "Local"; payloads = [ node (Record_pattern [ ("hops", node (Binding "hops")) ]) ] })
  in
  check "Local({ hops }) is an inline record pattern"
    (Translate.pattern (environment ()) inline_pattern = Some "Local { hops = hops; _ }");
  check "Ok({ hops }) is not an inline record (it needs the record's type)"
    (let environment = environment () in
     ignore (Translate.pattern environment (node (Tag_pattern { tag = "Ok"; payloads = [ node (Record_pattern [ ("hops", node (Binding "hops")) ]) ] })));
     kinds environment = [ Refusal.Pattern_parameter ]);
  check "Local({ hops: h }) builds an inline record"
    (text_of (node (Call { callee = node (Tag "Local"); arguments = [ node (Record { base = None; fields = [ { label = "hops"; value = variable "h" } ] }) ] }))
    = "(Local { hops = h })");
  (* Integer and `as` patterns. *)
  let pattern_typed line type_text =
    { (environment ()) with
      types =
        Checked_types.index
          [ { Checked_types.category = Checked_types.Pattern; tag = "test"; span = Some { Span.start = { line; column = 1 }; stop = { line; column = 2 } }; type_text } ] }
  in
  check "an integer pattern of a U64 is its literal"
    (Translate.pattern (pattern_typed 30 "U64") (node ~line:30 (Integer_pattern "0")) = Some "0");
  check "near miss: an integer pattern of an F64 is refused"
    (let e = pattern_typed 30 "F64" in
     ignore (Translate.pattern e (node ~line:30 (Integer_pattern "0")));
     kinds e = [ Refusal.Literal_of_type (Checked_type.Named "F64") ]);
  check "a negative integer pattern of an I64 is its literal in parentheses"
    (Translate.pattern (pattern_typed 30 "I64") (node ~line:30 (Integer_pattern "-1")) = Some "(-1)");
  check "and of an I32" (Translate.pattern (pattern_typed 30 "I32") (node ~line:30 (Integer_pattern "-5")) = Some "(-5)");
  check "near miss: a positive one of an I32 is bare" (Translate.pattern (pattern_typed 30 "I32") (node ~line:30 (Integer_pattern "5")) = Some "5");
  check "near miss: a negative one of a U64 is refused"
    (let e = pattern_typed 30 "U64" in
     ignore (Translate.pattern e (node ~line:30 (Integer_pattern "-1")));
     kinds e = [ Refusal.Literal_of_type (Checked_type.Named "U64") ]);
  (* OCaml's int holds below 2^62: a U64 or I64 literal of 2^62 or more is
     refused, decimal or hex, rather than read as min_int or wrapped. *)
  let wide_refused type_text raw =
    let environment = environment ~types:[ (8, type_text) ] () in
    Translate.expression environment (node ~line:8 (Integer raw)) = None && kinds environment = [ Refusal.Literal_past_62_bits raw ]
  in
  let narrow_kept type_text raw = text_of ~types:[ (8, type_text) ] (node ~line:8 (Integer raw)) = raw in
  check "a U64 literal of 2^62 is refused" (wide_refused "U64" "4611686018427387904");
  check "near miss: a U64 literal of 2^62 - 1 is its literal" (narrow_kept "U64" "4611686018427387903");
  check "an I64 hex literal of 2^62 is refused" (wide_refused "I64" "0x4000000000000000");
  check "near miss: an I64 hex literal of 2^62 - 1 is its literal" (narrow_kept "I64" "0x3FFFFFFFFFFFFFFF");
  check "a U64 hex literal OCaml would wrap is refused" (wide_refused "U64" "0x7FF8000000000000");
  check "a U64 literal past 2^64 is refused, not wrapped while read" (wide_refused "U64" "99999999999999999999999");
  check "underscores are digit separators: 2^62 written with them is refused" (wide_refused "U64" "4_611_686_018_427_387_904");
  check "near miss: 2^62 - 1 with them is kept" (narrow_kept "U64" "4_611_686_018_427_387_903");
  check "an octal literal of 2^62 is refused" (wide_refused "U64" "0o400000000000000000000");
  check "near miss: an octal literal of 2^62 - 1 is kept" (narrow_kept "U64" "0o377777777777777777777");
  check "a Dec literal of 2^62 is refused, not wrapped as an int" (wide_refused "Dec" "4611686018427387904");
  check "a Dec hex literal of 2^62 is refused" (wide_refused "Dec" "0x4000000000000000");
  check "near miss: a Dec literal of 2^62 - 1 is kept, an int with its marker"
    (let t = text_of ~types:[ (8, "Dec") ] (node ~line:8 (Integer "4611686018427387903")) in
     contains_text t "dec-as-int" && contains_text t "4611686018427387903");
  check "a binary literal of 2^62 is refused" (wide_refused "U64" ("0b1" ^ String.make 62 '0'));
  check "near miss: a binary literal of 2^62 - 1 is kept" (narrow_kept "U64" ("0b" ^ String.make 62 '1'));
  check "an integer pattern of a U64 of 2^62 is refused"
    (let e = pattern_typed 30 "U64" in
     Translate.pattern e (node ~line:30 (Integer_pattern "4611686018427387904")) = None
     && kinds e = [ Refusal.Literal_past_62_bits "4611686018427387904" ]);
  check "near miss: a negative I64 pattern of 2^62 - 1 is its literal in parentheses"
    (Translate.pattern (pattern_typed 30 "I64") (node ~line:30 (Integer_pattern "-4611686018427387903")) = Some "(-4611686018427387903)");
  check "a literal of an unknown shape stops the transpiler"
    (match Translate.is_past_62_bits "12u64" with _ -> false | exception Invalid_argument _ -> true);
  let map_of_as_cell = node (As_pattern { inner = node (Tag_pattern { tag = "MapOf"; payloads = [ node Wildcard ] }); name = "cell" }) in
  check "MapOf(_) as cell is OCaml's `as`" (Translate.pattern (environment ()) map_of_as_cell = Some "(Map_of (_) as cell)");
  check "and binds its name, to the whole pattern" (Translate.pattern_bindings map_of_as_cell = [ ("cell", map_of_as_cell) ]);
  check "near miss: MapOf(cell) binds the payload, not the whole"
    (match Translate.pattern_bindings (node (Tag_pattern { tag = "MapOf"; payloads = [ node (Binding "cell") ] })) with
     | [ ("cell", { shape = Binding "cell"; _ }) ] -> true
     | _ -> false);
  (* List patterns: alternatives of them as a branch, and one nested that binds nothing. *)
  let tag_of name payloads = node (Tag_pattern { tag = name; payloads }) in
  let branch_of pattern body = { pattern; guard = None; body } in
  let set_alternatives =
    node (Alternatives [ node (List_pattern [ tag_of "SetLocal" [ node (Binding "index") ] ]); node (List_pattern [ tag_of "SetBoxed" [ node (Binding "index") ] ]) ])
  in
  let alternatives_text = text_of (node (Match { scrutinee = variable "ops"; branches = [ branch_of set_alternatives (variable "index"); branch_of (node Wildcard) (variable "none") ] })) in
  check "alternatives of list patterns are a list branch, each a list"
    (contains_text alternatives_text "(Rlist.first_items ops 2)" && contains_text alternatives_text "| ([Set_local (index)] | [Set_boxed (index)]) ->");
  let nested_text = text_of (node (Match { scrutinee = variable "v"; branches = [ branch_of (tag_of "ObjectLit" [ node (List_pattern []) ]) (variable "a"); branch_of (node Wildcard) (variable "b") ] })) in
  check "a nested list pattern that binds nothing is a binder the branch's guard matches"
    (contains_text nested_text "| Object_lit (list_items_1) when (match Rlist.first_items list_items_1 1 with [] -> true | _ -> false) ->");
  check "near miss: a nested list pattern that binds a name is refused"
    (refused_by (node (Match { scrutinee = variable "v"; branches = [ branch_of (tag_of "ObjectLit" [ node (List_pattern [ node (Binding "x") ]) ]) (variable "x"); branch_of (node Wildcard) (variable "b") ] }))
     = [ Refusal.List_pattern_place ]);
  check "Iteration({ ..walk, next: n }) updates the inline record walk"
    (text_of (node (Call { callee = node (Tag "Iteration"); arguments = [ node (Record { base = Some (variable "walk"); fields = [ { label = "next"; value = variable "n" } ] }) ] }))
    = "(Iteration { walk with next = n })");
  check "near miss: Ok({ ..walk, next: n }) is no inline record (Ok's payload is a record type)"
    (Options.inline_record_build (node (Call { callee = node (Tag "Ok"); arguments = [ node (Record { base = Some (variable "walk"); fields = [ { label = "next"; value = variable "n" } ] }) ] })) = None);
  (* The second checkpoint's rules. *)
  let empty_record = node (Record { base = None; fields = [] }) in
  check "{} is ()" (text_of empty_record = "()");
  check "{} as List.repeat's argument is marked unit-as-data"
    (contains_text (text_of (node (Call { callee = node (Variable { qualifier = Some "List"; base = "repeat" }); arguments = [ empty_record; variable "n" ] }))) "unit-as-data");
  check "a plain argument is not marked"
    (not (contains_text (text_of (node (Call { callee = node (Variable { qualifier = Some "List"; base = "repeat" }); arguments = [ variable "x"; variable "n" ] }))) "unit-as-data"));
  check "a tuple is an OCaml tuple" (text_of (node (Tuple [ variable "a"; variable "b" ])) = "(a, b)");
  check "a tuple pattern is an OCaml tuple pattern"
    (Translate.pattern (environment ()) (node (Tuple_pattern [ node (Binding "a"); node Wildcard ])) = Some "(a, _)");
  let tuple_equal =
    node (Binary { operator = Equal; left = node (Tuple [ node ~line:3 (Variable { qualifier = None; base = "a" }) ]);
                   right = node (Tuple [ variable "b" ]) })
  in
  check "tuples are equal item by item, by type"
    (text_of ~types:[ (3, "U8") ] tuple_equal = "((U8.is_eq (a) (b)))");
  check "a tuple of untyped items is refused" (refused_by tuple_equal = [ Refusal.Operator_on_type None ]);
  (* Reachability: an entry reaches what it calls, and nothing else. *)
  let definition_calling name callees =
    { definition_span = None; definition_name = name; annotation = None;
      definition_value =
        node (Block (List.map (fun c -> node (Expression_statement (node (Call { callee = node (Variable { qualifier = Some "M"; base = c }); arguments = [] })))) callees)) }
  in
  let layer_module =
    { roc_module = { module_name = "M"; type_declarations = []; expects = 0; imports = [];
                     definitions = [ definition_calling "entry" [ "called" ]; definition_calling "called" []; definition_calling "unused" [ "called" ] ] };
      Reachability.index = Checked_types.index [] }
  in
  let reached = Reachability.reachable [ layer_module ] [ ("M", "entry") ] in
  check "an entry is reachable" (reached "M" "entry");
  check "what an entry calls is reachable" (reached "M" "called");
  check "what nothing reachable calls is not" (not (reached "M" "unused"));
  (* var: shadowing, fold, and a ref when neither applies. *)
  let var_body statements = function_definition "f" "x" (node (Block statements)) in
  let text_of_definition d = match Translate.definition (environment ()) d with Some (_, text) -> text | None -> "refused" in
  let assign v value = node (Assign { variable = v; assigned = value }) in
  let declare v init = node (Var { variable = v; initial = init }) in
  let read_out v = node (Expression_statement (variable v)) in
  let shadowed = text_of_definition (var_body [ declare "$y" (variable "x"); assign "$y" (variable "x"); read_out "$y" ]) in
  check "straight-line assignments shadow" (contains_text shadowed "let y = (x) in" && contains_text shadowed "let y = x in" && not (contains_text shadowed "ref"));
  let for_loop body = node (For { item = node (Binding "item"); items = variable "xs"; body = node (Block body) }) in
  let folded = text_of_definition (var_body [ declare "$y" (variable "x"); for_loop [ assign "$y" (variable "item") ]; read_out "$y" ]) in
  check "a loop of one assignment folds" (contains_text folded "Rlist.fold_left (fun y item ->");
  let with_ref =
    text_of_definition
      (var_body [ declare "$y" (variable "x"); for_loop [ assign "$y" (variable "item"); node (Expression_statement (variable "item")) ]; read_out "$y" ])
  in
  let step_loop_step =
    text_of_definition
      (var_body [ declare "$y" (variable "x"); node (Let { pattern = node (Binding "before"); bound = variable "$y" }); assign "$y" (variable "x");
                  for_loop [ assign "$y" (variable "item"); node (Let { pattern = node (Binding "z"); bound = variable "$y" }); assign "$y" (variable "z") ];
                  assign "$y" (variable "x"); read_out "$y" ])
  in
  check "step, loop, step: shadows and a fold, no ref"
    (contains_text step_loop_step "let y = x in" && contains_text step_loop_step "Rlist.fold_left (fun y item ->" && not (contains_text step_loop_step "ref"));
  let nested_loop =
    text_of_definition
      (var_body [ declare "$y" (variable "x"); for_loop [ for_loop [ assign "$y" (variable "item") ] ]; read_out "$y" ])
  in
  check "an assignment in a nested loop keeps a ref" (contains_text nested_loop "ref");
  check "a loop with more straight-line statements folds" (contains_text with_ref "Rlist.fold_left (fun y item ->" && not (contains_text with_ref "ref"));
  let branchy =
    text_of_definition
      (var_body
         [ declare "$y" (variable "x");
           for_loop [ node (Expression_statement (node (If { condition = node (Tag "True"); then_branch = node (Block [ assign "$y" (variable "item") ]); else_branch = None }))) ];
           read_out "$y" ])
  in
  check "an assignment inside an if in the loop keeps a ref" (contains_text branchy "ref" && contains_text branchy "y :=");
  let in_branch =
    text_of_definition
      (var_body [ declare "$y" (variable "x"); node (Expression_statement (node (If { condition = node (Tag "True"); then_branch = node (Block [ assign "$y" (variable "x") ]); else_branch = None }))); read_out "$y" ])
  in
  check "an assignment inside an if keeps a ref" (contains_text in_branch "ref");
  (* Another module's alias, matched by shape when exactly one fits. *)
  let imported aliases = { (environment ()) with imported_aliases = aliases } in
  let where_shape = Checked_type.Record { fields = [ ("line", Checked_type.Named "U64"); ("column", Checked_type.Named "U64") ]; record_is_open = false } in
  check "a shape one imported alias declares is that alias"
    (Option.map (fun r -> r.Translate.ocaml_type) (Translate.record_alias (imported [ ("Ast.Where", [ "column"; "line" ]) ]) where_shape) = Some "Ast.where");
  check "a shape two imported aliases declare is neither"
    (Translate.record_alias (imported [ ("Ast.Where", [ "column"; "line" ]); ("Lexer.TokenPlace", [ "column"; "line" ]) ]) where_shape = None);
  (* A record literal passed to an annotated function: the callee's
     parameter type settles a shape two declared records share. *)
  let place_record = node ~line:70 (Record { base = None; fields = [ { label = "line"; value = variable "l" }; { label = "column"; value = variable "c" } ] }) in
  let call_with_place callee_module =
    node (Call { callee = node (Variable { qualifier = Some callee_module; base = "at" }); arguments = [ variable "s"; place_record ] })
  in
  let two_places_environment () =
    { (environment ~types:[ (70, "{ column : U64, line : U64 }") ] ()) with
      imported_aliases = [ ("P.Where", [ "column"; "line" ]); ("Q.Place", [ "column"; "line" ]) ];
      parameter_annotations = [ (("Q", "at"), [ node (Type_name "Q.State"); node (Type_name "Q.Place") ]) ] }
  in
  check "a record argument takes the type the callee's annotation gives its parameter"
    (match Translate.expression (two_places_environment ()) (call_with_place "Q") with Some t -> contains_text t ": Q.place)" | None -> false);
  check "near miss: a callee's annotation writing the type unqualified settles nothing"
    (let e = { (two_places_environment ()) with parameter_annotations = [ (("Q", "at"), [ node (Type_name "State"); node (Type_name "Place") ]) ] } in
     Translate.expression e (call_with_place "Q") = None
     && match kinds e with [ Refusal.Anonymous_record _ ] -> true | _ -> false);
  check "near miss: a callee with no annotation in the run leaves the shape unsettled"
    (let e = two_places_environment () in
     Translate.expression e (call_with_place "R") = None
     && match kinds e with [ Refusal.Anonymous_record _ ] -> true | _ -> false);
  (* Pairs, opt in by table; any other shape is not a pair. *)
  let record_of labels = node (Record { base = None; fields = List.map (fun l -> { label = l; value = variable l }) labels }) in
  check "a listed shape is a pair in the table's order" (text_of (record_of [ "exponent"; "mantissa" ]) = "(mantissa, exponent)");
  check "an unlisted shape is no pair" (refused_by (record_of [ "whole"; "fraction" ]) = [ Refusal.Record_literal ]);
  check "a listed record pattern is a pair pattern"
    (Translate.pattern (environment ()) (node (Record_pattern [ ("exponent", node (Binding "e")); ("mantissa", node (Binding "m")) ])) = Some "(m, e)");
  (* Shadowing inside a match arm's block. *)
  let in_arm =
    text_of_definition
      (function_definition "f" "x"
         (node
            (Match
               { scrutinee = variable "x";
                 branches =
                   [ { pattern = node Wildcard; guard = None;
                       body = node (Block [ declare "$y" (variable "x"); assign "$y" (variable "x"); read_out "$y" ]) } ] })))
  in
  check "a var in a match arm shadows" (contains_text in_arm "let y = x in" && not (contains_text in_arm "ref"));
  (* A var spelled as a parameter (`var $x = x`) is primed, so the parameter stays readable. *)
  let primed = text_of_definition (function_definition "f" "x" (node (Block [ declare "$x" (variable "x"); assign "$x" (variable "x"); read_out "$x" ]))) in
  check "a var spelled as its function's parameter is primed" (contains_text primed "x'" && contains_text primed "= x");
  let unprimed = text_of_definition (function_definition "f" "x" (node (Block [ declare "$y" (variable "x"); assign "$y" (variable "x"); read_out "$y" ]))) in
  check "near miss: a var of another spelling is not" (not (contains_text unprimed "'"));
  (* Anonymous types get names by place, or names.txt's. *)
  let union = node (Type_tag_union [ { tag_name = "Matches"; payload_types = [] }; { tag_name = "Otherwise"; payload_types = [] } ]) in
  let case_module =
    { module_name = "M"; definitions = []; expects = 0; imports = [];
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Case";
            definition = node (Type_record [ { field_name = "test"; field_type = union } ]); type_parameters = [] } ] }
  in
  let plain_names = (Names.of_renames (Hashtbl.create 1)) in
  let _, added, _ = Anonymous_types.name_types plain_names case_module in
  check "a union in a record field is named record_field" (List.map (fun d -> d.type_name) added = [ "case_test" ]);
  let renamed = Hashtbl.create 1 in
  Hashtbl.replace renamed "M.Case.test" "switch_case_condition";
  let _, added, _ = Anonymous_types.name_types (Names.of_renames (renamed)) case_module in
  check "names.txt names it better" (List.map (fun d -> d.type_name) added = [ "switch_case_condition" ]);
  let aliased = { case_module with type_declarations = [ { (List.hd case_module.type_declarations) with definition = node (Type_record [ { field_name = "test"; field_type = u8 } ]) } ] } in
  check "a field with a named type names nothing" ((fun (_, added, _) -> added) (Anonymous_types.name_types plain_names aliased) = []);
  (* A union in a tag's payload inside a field's union: `<union>_<tag>`. *)
  let inner = node (Type_tag_union [ { tag_name = "Slot"; payload_types = [ u8 ] }; { tag_name = "Boxed"; payload_types = [ u8 ] } ]) in
  let frame = node (Type_tag_union [ { tag_name = "Declared"; payload_types = [ inner ] }; { tag_name = "Undeclared"; payload_types = [] } ]) in
  let program_module =
    { case_module with
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Program";
            definition = node (Type_record [ { field_name = "frame"; field_type = frame } ]); type_parameters = [] } ] }
  in
  let _, added, _ = Anonymous_types.name_types plain_names program_module in
  check "a union in a payload of a field's union is named union_tag, and the outer names it"
    (List.sort compare (List.map (fun d -> d.type_name) added) = [ "program_frame"; "program_frame_declared" ]
     && List.exists
          (fun d ->
            d.type_name = "program_frame"
            && match d.definition.shape with
               | Type_tag_union tags -> List.exists (fun t -> t.payload_types <> [] && List.for_all (fun (p : type_expression) -> p.shape = Type_name "M.program_frame_declared") t.payload_types) tags
               | _ -> false)
          added);
  let flat_frame = node (Type_tag_union [ { tag_name = "Declared"; payload_types = [ u8 ] }; { tag_name = "Undeclared"; payload_types = [] } ]) in
  let _, added, _ =
    Anonymous_types.name_types plain_names
      { program_module with type_declarations = [ { (List.hd program_module.type_declarations) with definition = node (Type_record [ { field_name = "frame"; field_type = flat_frame } ]) } ] }
  in
  check "near miss: a payload of no union names one type" (List.map (fun d -> d.type_name) added = [ "program_frame" ]);
  (* Field and tag renames keyed by their type. *)
  let keyed = Hashtbl.create 2 in
  Hashtbl.replace keyed "M.ForLoop:body" "for_body";
  Hashtbl.replace keyed "M.ObjectPart:Spread" "Object_spread";
  let keyed_environment = { (environment ()) with names = (Names.of_renames (keyed)) } in
  check "a field keyed by its type is renamed" (Translate.field_name keyed_environment ~roc_type:"M.ForLoop" "body" = "for_body");
  check "the same field of another type is not" (Translate.field_name keyed_environment ~roc_type:"M.WhileLoop" "body" = "body");
  let declare_union name =
    Translate.type_declaration keyed_environment
      { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = name; type_parameters = [];
        definition = node (Type_tag_union [ { tag_name = "Spread"; payload_types = [] } ]) }
  in
  check "a tag keyed by its union is renamed" (declare_union "ObjectPart" = Some "object_part = Object_spread");
  check "the same tag of another union is not" (declare_union "Element" = Some "element = Spread");
  (* A union the checker printed as its shape: the one declared union with those tags. *)
  let unions declared =
    let union_module (qualified, tags) =
      let at = String.index qualified '.' in
      { module_name = String.sub qualified 0 at; definitions = []; expects = 0; imports = [];
        type_declarations =
          [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = String.sub qualified (at + 1) (String.length qualified - at - 1); type_parameters = [];
              definition = node (Type_tag_union (List.map (fun t -> { tag_name = t; payload_types = [] }) tags)) } ] }
    in
    { (environment ()) with declared_unions = declared; equality_declared = Equality.declared_types (List.map union_module declared) }
  in
  let shape = Some (Checked_type.Tag_union { tags = [ ("Hole", []); ("Single", []) ]; union_is_open = false }) in
  check "a union shape one declared union has is that union"
    (Translate.union_of (unions [ ("Ast.Element", [ "Hole"; "Single" ]) ]) shape = Some "Ast.Element");
  check "a union shape two declared unions have is neither"
    (Translate.union_of (unions [ ("Ast.Element", [ "Hole"; "Single" ]); ("Other.Kind", [ "Hole"; "Single" ]) ]) shape = None);
  (* A name that is exactly a preposition is flagged, never renamed. *)
  check "a binding `at` is flagged and kept" (let t = text_of (binding "at") in contains_text t "bare-preposition-name" && contains_text t "let at =");
  check "a binding `atlas` is not flagged" (not (contains_text (text_of (binding "atlas")) "bare-preposition-name"));
  (* The triage markers on a destructured record parameter. *)
  let at_record = node (Type_name "M.Place") in
  let destructured fields =
    { definition_span = None; definition_name = "show"; annotation = Some (node (Type_function { parameters = [ at_record ]; result = u8 }));
      definition_value = node (Lambda { parameters = [ node (Record_pattern (List.map (fun f -> (f, node (Binding f))) fields)) ]; body = variable "line" }) }
  in
  let place_environment =
    { (environment ()) with
      record_aliases = [ ("Place", [ "column"; "line" ]) ];
      calls_to = [ ("show", [ [ node (Record { base = None; fields = [ { label = "line"; value = text "1" }; { label = "column"; value = text "2" } ] }) ] ]) ] }
  in
  let notes_of d = match Translate.definition place_environment d with Some (notes, _) -> notes | None -> "refused" in
  let full = notes_of (destructured [ "line"; "column" ]) in
  check "a destructured record parameter gets the named-arguments analysis"
    (contains_text full "record-as-named-arguments: 1 callers, every one a literal; reads every field"
    && contains_text full "suggested: show ~line ~column");
  check "a string field filled by literals is a tag candidate" (contains_text full "tag candidates: line only \"1\"");
  check "reading every field gives no unread-field marker" (not (contains_text full "unread-field"));
  check "no caller building a literal gives no analysis"
    (match Translate.definition { place_environment with calls_to = [ ("show", [ [ variable "p" ] ]) ] } (destructured [ "line"; "column" ]) with
     | Some (n, _) -> not (contains_text n "record-as-named-arguments")
     | None -> false);
  check "a printer's tag candidates say to keep the strings"
    (contains_text (match Translate.definition { place_environment with is_printer = true } (destructured [ "line"; "column" ]) with Some (n, _) -> n | None -> "") "printed in the oracle: keep the strings");
  check "a parameter bound whole gets no analysis"
    (not (contains_text (notes_of { (destructured []) with definition_value = node (Lambda { parameters = [ node (Binding "place") ]; body = variable "place" }) }) "record-as-named-arguments"));
  check "a field never bound gives an unread-field marker" (contains_text (notes_of (destructured [ "line" ])) "unread-field: show never reads column");
  (* Review fixes. *)
  let two_vars =
    text_of_definition
      (var_body [ declare "$y" (variable "x"); declare "$z" (variable "x");
                  for_loop [ assign "$y" (variable "item"); assign "$z" (variable "item") ]; read_out "$y" ])
  in
  check "a loop assigning two outer vars folds neither" (contains_text two_vars "y := " && contains_text two_vars "z := ");
  let own_inner =
    text_of_definition
      (var_body [ declare "$y" (variable "x");
                  for_loop [ assign "$y" (node (Block [ declare "$w" (variable "item"); assign "$w" (variable "item"); read_out "$w" ])) ];
                  read_out "$y" ])
  in
  check "a var the loop declares itself doesn't stop the fold" (contains_text own_inner "Rlist.fold_left (fun y item ->");
  check "a plain read in the var's own initializer is accepted"
    (refused_definition (function_definition "f" "y" (node (Block [ declare "$y" (variable "y"); read_out "$y" ]))) = []);
  (* Operands that may fail are evaluated in source order. *)
  let failing name argument = node (Try_or_return (node (Call { callee = node (Variable { qualifier = Some "M"; base = name }); arguments = [ variable argument ] }))) in
  let two_failing = node (Call { callee = node (Variable { qualifier = Some "M"; base = "f" }); arguments = [ failing "a" "x"; failing "b" "y" ] }) in
  let ordered =
    match Translate.definition (environment ())
            (function_definition ~result:(node (Type_apply { constructor = "Try"; arguments = [ u8; u8 ] })) "g" "x"
               (node (Block [ node (Expression_statement two_failing) ]))) with
    | Some (_, text) -> text
    | None -> ""
  in
  let position needle =
    let n = String.length needle in
    let rec from i = if i + n > String.length ordered then -1 else if String.sub ordered i n = needle then i else from (i + 1) in
    from 0
  in
  check "f(a(x)?, b(y)?) binds a's result before b's"
    (position "let evaluated_1 = " >= 0 && position "(a (x))" >= 0 && position "(a (x))" < position "(b (y))"
    && position "let evaluated_1 = " < position "let evaluated_2 = ");
  check "pure arguments stay inline" (not (contains_text (text_of (node (Call { callee = node (Variable { qualifier = Some "M"; base = "f" }); arguments = [ variable "a"; variable "b" ] }))) "evaluated_"));
  (* Milestone 5's mechanical rules. *)
  let pat p = Translate.pattern (environment ()) (node p) in
  check "a string pattern is an OCaml string pattern" (pat (String_pattern "class") = Some "\"class\"");
  check "alternatives are an or-pattern" (pat (Alternatives [ node (Tag_pattern { tag = "Null"; payloads = [] }); node (Tag_pattern { tag = "Undefined"; payloads = [] }) ]) = Some "(Null | Undefined)");
  let guarded =
    text_of (node (Match { scrutinee = variable "x"; branches = [ { pattern = node (Binding "y"); guard = Some (node (Tag "True")); body = variable "y" } ] }))
  in
  check "a guard is `when`" (contains_text guarded "| y when true -> (y)");
  check "an unguarded branch has no `when`"
    (not (contains_text (text_of (node (Match { scrutinee = variable "x"; branches = [ { pattern = node (Binding "y"); guard = None; body = variable "y" } ] }))) "when"));
  check "a return where a value is due needs the handler" (refused_by (node (Return_expression (variable "x"))) = [ Refusal.Return_without_handler ]);
  check "a function type is an OCaml arrow" (type_of (node (Type_function { parameters = [ u8 ]; result = u8 })) = Some "(int -> int)");
  let str_starts = node (Method_call { receiver = node ~line:4 (Variable { qualifier = None; base = "s" }); method_name = "starts_with"; arguments = [ text "#" ] }) in
  check "Str.starts_with is the library's own" (text_of ~types:[ (4, "Str") ] str_starts = "(Rstr.starts_with (s) (\"#\"))");
  let method_on type_text method_name arguments =
    text_of ~types:[ (4, type_text) ] (node (Method_call { receiver = node ~line:4 (Variable { qualifier = None; base = "s" }); method_name; arguments }))
  in
  check "a method on I32 is the library's I32" (method_on "I32" "to_f64" [] = "(I32.to_f64 (s))");
  check "a method on a Try is the library's Rtry" (method_on "Try(U64, [OutOfRange])" "map_err" [ variable "f" ] = "(Rtry.map_err (s) (f))");
  check "near miss: a method on I16 is refused"
    (let environment = environment ~types:[ (4, "I16") ] () in
     ignore (Translate.expression environment (node (Method_call { receiver = node ~line:4 (Variable { qualifier = None; base = "s" }); method_name = "to_f64"; arguments = [] })));
     kinds environment = [ Refusal.Method_on_type (Checked_type.Named "I16") ]);
  (* sort_with: Rlist.sort_with told the comparator's union's Before and Same,
     the union its own module names when two modules name the shape. *)
  let order_union module_name =
    { module_name; definitions = []; expects = 0; imports = [];
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "order"; type_parameters = [];
            definition = node (Type_tag_union (List.map (fun t -> { tag_name = t; payload_types = [] }) [ "Before"; "Same"; "After" ])) } ] }
  in
  let sort_call qualifier =
    node
      (Method_call
         { receiver = node ~line:4 (Variable { qualifier = None; base = "xs" }); method_name = "sort_with";
           arguments = [ node ~line:5 (Variable { qualifier; base = "cmp" }) ] })
  in
  let sorted_text declared_in qualifier =
    let environment =
      { (environment ~types:[ (4, "List(U8)"); (5, "U8, U8 -> [Before, Same, After]") ] ()) with
        equality_declared = Equality.declared_types (List.map order_union declared_in) }
    in
    match Translate.expression environment (sort_call qualifier) with Some text -> text | None -> "refused"
  in
  check "sort_with names this module's Before and Same"
    (sorted_text [ "M"; "N" ] None = "(Rlist.sort_with ~before:Before ~same:Same (xs) (cmp))");
  check "sort_with: another module's comparator, that module's constructors"
    (contains_text (sorted_text [ "M"; "N" ] (Some "N")) "~before:N.Before ~same:N.Same");
  check "near miss: no union of the shape is refused" (sorted_text [] None = "refused");
  (* `==` on a type with a hand-written is_eq (names.txt) calls it, and
     derives nothing (Lexer.TokenKind's, front_end/lexer.ml). *)
  let kind_module =
    { module_name = "Lexer"; definitions = []; expects = 0; imports = [];
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "TokenKind"; type_parameters = [];
            definition = node (Type_tag_union [ { tag_name = "End"; payload_types = [] }; { tag_name = "Name"; payload_types = [ node (Type_name "Str") ] } ]) } ] }
  in
  let kind_equality renamed =
    let renames = Hashtbl.create 1 in
    if renamed then Hashtbl.replace renames "Lexer.TokenKind.is_eq" "token_kind_is_eq";
    let environment = { (environment ()) with names = (Names.of_renames renames); equality_declared = Equality.declared_types [ kind_module ] } in
    let equality = Translate.derived_equality environment (Checked_type.Named "Lexer.TokenKind") in
    (equality, environment.equality_wanted)
  in
  check "a hand-written is_eq is called, nothing derived" (kind_equality true = (Some "Lexer.token_kind_is_eq", []));
  check "near miss: none hand-written, the derived one, wanted" (snd (kind_equality false) = [ "Lexer.TokenKind" ]);
  (* A tag built where another union of its module shares its name is
     written with its union's type (KavaChecks' two `Typed`s). *)
  let shape_union =
    { module_name = "M"; definitions = []; expects = 0; imports = [];
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "shape"; type_parameters = [];
            definition = node (Type_tag_union [ { tag_name = "Typed"; payload_types = [ u8 ] }; { tag_name = "Untyped"; payload_types = [] } ]) } ] }
  in
  let typed_text others =
    let environment =
      { (environment ~types:[ (6, "[Typed(U8), Untyped]") ] ()) with
        equality_declared = Equality.declared_types [ shape_union ];
        declared_unions = ("M.shape", [ "Typed"; "Untyped" ]) :: others }
    in
    Translate.expression environment (node ~line:6 (Call { callee = node (Tag "Typed"); arguments = [ variable "x" ] }))
  in
  check "a tag another union of its module shares is ascribed its union" (typed_text [ ("M.result", [ "Typed"; "Void" ]) ] = Some "(Typed (x) : shape)");
  check "near miss: a tag its module's unions don't share is not" (typed_text [ ("N.result", [ "Typed"; "Void" ]) ] = Some "Typed (x)");
  let imported_parsed = { (environment ()) with imported_aliases = [ ("Other.Parsed", [ "parser"; "value" ]) ] } in
  check "another module's generic alias leaves its argument to OCaml"
    (Option.map (fun r -> r.Translate.ocaml_type)
       (Translate.record_alias imported_parsed (Checked_type.Applied { constructor = "Other.Parsed"; arguments = [ Checked_type.Named "Str" ] }))
    = Some "_ Other.parsed");
  check "an undeclared generic alias is none"
    (Translate.record_alias imported_parsed (Checked_type.Applied { constructor = "Other.Unknown"; arguments = [ Checked_type.Named "Str" ] }) = None);
  let level_module =
    { module_name = "M"; definitions = []; expects = 0; imports = [];
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Level"; type_parameters = [];
            definition = node (Type_apply { constructor = "List"; arguments = [ node (Type_record [ { field_name = "punct"; field_type = u8 } ]) ] }) } ] }
  in
  check "a list alias of anonymous records names its item" (List.map (fun d -> d.type_name) ((fun (_, added, _) -> added) (Anonymous_types.name_types plain_names level_module)) = [ "level_item" ]);
  (* A record field holding a list of anonymous records (KavaState.Contracted's
     `parameters`): the item is `<record>_<field>`, and a union in the item's
     field is named beneath it. *)
  let contracted_module parameters =
    { level_module with
      type_declarations =
        [ { (List.hd level_module.type_declarations) with
            type_name = "Contracted";
            definition = node (Type_record [ { field_name = "site"; field_type = u8 }; { field_name = "parameters"; field_type = parameters } ]) } ] }
  in
  let item_record = node (Type_record [ { field_name = "name"; field_type = u8 }; { field_name = "shape"; field_type = union } ]) in
  let named_in parameters =
    let m, added, _ = Anonymous_types.name_types plain_names (contracted_module (node (Type_apply { constructor = "List"; arguments = [ parameters ] }))) in
    let item_type =
      match (List.hd m.type_declarations).definition.shape with
      | Type_record [ _; { field_type = { shape = Type_apply { constructor = "List"; arguments = [ { shape = Type_name n; _ } ] }; _ }; _ } ] -> n
      | _ -> "not a named list item"
    in
    (List.sort compare (List.map (fun d -> d.type_name) added), item_type)
  in
  check "a field's list of anonymous records names its item, and the item's union"
    (named_in item_record = ([ "contracted_parameters"; "contracted_parameters_shape" ], "M.contracted_parameters"));
  check "near miss: a field's list of a named type names nothing" (named_in u8 = ([], "U8"));
  (* `?` in the result position is `let*`; `if c { return x }` makes the rest the else. *)
  let try_fn body = function_definition ~result:(node (Type_apply { constructor = "Try"; arguments = [ u8; u8 ] })) "g" "x" body in
  let let_star = text_of_definition (try_fn (node (Block [ node (Let { pattern = node (Binding "y"); bound = node (Try_or_return (variable "x")) }); node (Expression_statement (ok_of (variable "y"))) ]))) in
  check "a `?` in the result position is a let*" (contains_text let_star "let* tried_1 = x in" && not (contains_text let_star "Early_return"));
  let early =
    text_of_definition
      (try_fn
         (node (Block [ node (Expression_statement (node (If { condition = variable "c"; then_branch = node (Block [ node (Return (ok_of (variable "x"))) ]); else_branch = None })));
                        node (Expression_statement (ok_of (variable "x"))) ])))
  in
  check "`if c { return x }` and the rest is an if with the rest as its else" (contains_text early "(if c then" && contains_text early "else " && not (contains_text early "Early_return"));
  let in_loop_try = text_of_definition (try_fn (node (Block [ node (For { item = node (Binding "item"); items = variable "xs"; body = node (Block [ node (Expression_statement (node (Try_or_return (variable "item")))) ]) }); node (Expression_statement (ok_of (variable "x"))) ]))) in
  check "a `?` in a loop keeps the Early_return exception" (contains_text in_loop_try "Early_return");
  (* Dec as int: whole literals, `+`, `-`, comparisons; a product is refused. *)
  let dec_literal = node ~line:8 (Integer "0") in
  check "a Dec literal is an int with a marker" (let t = text_of ~types:[ (8, "Dec") ] dec_literal in contains_text t "dec-as-int" && contains_text t "0");
  let dec_operand = node ~line:8 (Variable { qualifier = None; base = "d" }) in
  check "Dec + is I64.plus" (contains_text (text_of ~types:[ (8, "Dec") ] (node (Binary { operator = Plus; left = dec_operand; right = variable "one" }))) "I64.plus");
  check "Dec * is refused"
    (let environment = environment ~types:[ (8, "Dec") ] () in
     ignore (Translate.expression environment (node (Binary { operator = Times; left = dec_operand; right = variable "one" })));
     kinds environment = [ Refusal.Operator_on_type (Some (Checked_type.Named "Dec")) ]);
  (* Derived equality: a declared union, compared, gets its own is_eq. *)
  let break_module =
    { module_name = "Lex"; definitions = []; expects = 0; imports = [];
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Break"; type_parameters = [];
            definition = node (Type_tag_union [ { tag_name = "SameLine"; payload_types = [] }; { tag_name = "NewLine"; payload_types = [] } ]) } ] }
  in
  let declared = Equality.declared_types [ break_module ] in
  check "a union shape resolves to its declared union"
    (Equality.resolve declared (Checked_type.Tag_union { tags = [ ("NewLine", []); ("SameLine", []) ]; union_is_open = false }) = Some "Lex.Break");
  check "an unknown shape resolves to nothing"
    (Equality.resolve declared (Checked_type.Tag_union { tags = [ ("Other", []) ]; union_is_open = false }) = None);
  (match Equality.functions_text ~cut_over:[ "Lex" ] ~from:Equality.Equality_module plain_names declared [ "Lex.Break" ] with
   | Some text ->
     check "the derived equality matches each tag with itself"
       (contains_text text "break_is_eq (a : Lex.break) (b : Lex.break)" && contains_text text "| Lex.Same_line, Lex.Same_line -> true"
       && contains_text text "| _ -> false")
   | _ -> check "the derived equality is written" false);
  let compared = environment ~types:[ (6, "[NewLine, SameLine]") ] () in
  let compared = { compared with equality_declared = declared; cut_over = [ "Lex" ] } in
  let text =
    Translate.expression compared
      (node (Binary { operator = Equal; left = node ~line:6 (Variable { qualifier = None; base = "a" }); right = variable "b" }))
  in
  check "`==` on a declared union calls its derived equality"
    (text = Some "(Equality.break_is_eq (a) (b))" && compared.equality_wanted = [ "Lex.Break" ]);
  (* `=` for derived equality (Equality.structural_refusal), each rule
     beside its near miss. M.Kind holds one payload of [payload]. *)
  let declaration name definition = { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = name; type_parameters = []; definition } in
  let kind_holding payload =
    declaration "Kind" (node (Type_tag_union [ { tag_name = "Plain"; payload_types = [] }; { tag_name = "Holding"; payload_types = [ payload ] } ]))
  in
  let inner = declaration "Inner" (node (Type_tag_union [ { tag_name = "A"; payload_types = [] }; { tag_name = "B"; payload_types = [] } ])) in
  let in_m declarations = Equality.declared_types [ { module_name = "M"; definitions = []; expects = 0; imports = []; type_declarations = declarations } ] in
  let refusal ?(names = plain_names) ?(cut_over = []) declarations = Equality.structural_refusal ~cut_over names (in_m declarations) "M.Kind" in
  let hand_is_eq =
    let renames = Hashtbl.create 1 in
    Hashtbl.replace renames "M.Inner.is_eq" "inner_equal";
    (Names.of_renames renames)
  in
  check "a union of declared, number, Str, F64 and list parts is decided by `=`"
    (refusal [ kind_holding (node (Type_name "Inner")); inner ] = None
     && refusal [ kind_holding (node (Type_apply { constructor = "List"; arguments = [ node (Type_name "F64") ] })) ] = None
     && refusal [ kind_holding (node (Type_record [ { field_name = "s"; field_type = node (Type_name "Str") } ])) ] = None);
  check "a part with a hand-written is_eq keeps the derived equality"
    (match refusal ~names:hand_is_eq [ kind_holding (node (Type_name "Inner")); inner ] with
     | Some why -> contains_text why "M.Inner has a hand-written is_eq"
     | None -> false);
  check "near miss: the same part, no hand is_eq (above), is `=`" (refusal [ kind_holding (node (Type_name "Inner")); inner ] = None);
  let own_is_eq =
    let renames = Hashtbl.create 1 in
    Hashtbl.replace renames "M.Kind.is_eq" "kind_equal";
    (Names.of_renames renames)
  in
  check "the compared type's own hand-written is_eq keeps it derived"
    (match refusal ~names:own_is_eq [ kind_holding u8 ] with Some why -> contains_text why "M.Kind has a hand-written is_eq" | None -> false);
  let list_of item = node (Type_apply { constructor = "List"; arguments = [ item ] }) in
  check "a List of Dict keeps it derived (Dict's shape is its insertion order's)"
    (refusal [ kind_holding (list_of (node (Type_apply { constructor = "Dict"; arguments = [ u8; u8 ] }))) ] <> None);
  check "a List of functions keeps it derived"
    (refusal [ kind_holding (list_of (node (Type_function { parameters = [ u8 ]; result = u8 }))) ] <> None);
  check "near miss: a List of U8 is `=`" (refusal [ kind_holding (list_of u8) ] = None);
  check "a function part keeps it derived"
    (refusal [ kind_holding (node (Type_function { parameters = [ u8 ]; result = u8 })) ] <> None);
  check "a type variable part keeps it derived" (refusal [ kind_holding (node (Type_variable "a")) ] <> None);
  check "a Dict part keeps it derived (no rule)"
    (refusal [ kind_holding (node (Type_apply { constructor = "Dict"; arguments = [ u8; u8 ] })) ] <> None);
  check "a cut-over module's type keeps it derived" (refusal ~cut_over:[ "M" ] [ kind_holding u8 ] <> None);
  check "near miss: the same type, not cut over, is `=`" (refusal [ kind_holding u8 ] = None);
  let recursive = declaration "Kind" (node (Type_tag_union [ { tag_name = "Leaf"; payload_types = [] }; { tag_name = "Node"; payload_types = [ node (Type_name "Kind") ] } ])) in
  check "a recursive type is checked once, and is `=`" (refusal [ recursive ] = None);
  let decided = Equality.decide_structural ~cut_over:[] hand_is_eq (in_m [ kind_holding (node (Type_name "Inner")); inner ]) [ "M.Kind"; "M.Inner" ] in
  check "decide_structural: Inner (its own hand is_eq) and Kind (holding it) both keep theirs, with why"
    (decided.structural_types = [] && List.map fst decided.derived_kept = [ "M.Kind"; "M.Inner" ]);
  (match
     Equality.functions_text ~structural:[ "M.Inner" ] ~cut_over:[] ~from:(Equality.Module "M") plain_names
       (in_m [ kind_holding (node (Type_name "Inner")); inner ])
       [ "M.Kind"; "M.Inner" ]
   with
   | Some text ->
     check "a derived equality compares a `=` part with `( = )`, and none is written for that part"
       (contains_text text "kind_is_eq" && contains_text text "( = )" && not (contains_text text "inner_is_eq"))
   | None -> check "the derived equality is written" false);
  let structural_compared = { compared with structural_types = [ "Lex.Break" ]; equality_wanted = [] } in
  let comparing operator =
    Translate.expression structural_compared
      (node (Binary { operator; left = node ~line:6 (Variable { qualifier = None; base = "a" }); right = variable "b" }))
  in
  check "`==` on a type `=` decides is `=`, and `!=` is `<>`"
    (comparing Equal = Some "((a) = (b))" && comparing Not_equal = Some "((a) <> (b))"
     && structural_compared.equality_wanted = [ "Lex.Break" ]);
  (* An inner read of a chain, untyped by the checker, takes its declared field's type. *)
  let parsed_module =
    { module_name = "P"; definitions = []; expects = 0; imports = [];
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Parsed"; type_parameters = [ "a" ];
            definition = node (Type_record [ { field_name = "parser"; field_type = node (Type_name "P.State") }; { field_name = "value"; field_type = node (Type_variable "a") } ]) } ] }
  in
  let chain_environment = { (environment ()) with equality_declared = Equality.declared_types [ parsed_module ] } in
  let parsed_of x = Checked_type.Applied { constructor = "P.Parsed"; arguments = [ Checked_type.Named x ] } in
  check "a declared field's type is the chain's inner type" (Translate.declared_field_type chain_environment "parser" (parsed_of "Str") = Some (Checked_type.Named "P.State"));
  check "a type variable's field takes the argument" (Translate.declared_field_type chain_environment "value" (parsed_of "Str") = Some (Checked_type.Named "Str"));
  check "an undeclared field has no type" (Translate.declared_field_type chain_environment "nothing" (parsed_of "Str") = None);
  (* A value whose `?` sits in a branch is lifted to a Try and bound with let*. *)
  let try_fn2 body = function_definition ~result:(node (Type_apply { constructor = "Try"; arguments = [ u8; u8 ] })) "g" "x" body in
  let lifted =
    text_of_definition
      (try_fn2
         (node
            (Block
               [ node (Let { pattern = node (Binding "y");
                             bound = node (If { condition = variable "c"; then_branch = node (Block [ node (Expression_statement (node (Try_or_return (variable "x")))) ]); else_branch = Some (variable "x") }) });
                 node (Expression_statement (ok_of (variable "y"))) ])))
  in
  check "a branch's `?` in a bound value lifts the value to a Try" (contains_text lifted "let* y = " && contains_text lifted "Ok (" && not (contains_text lifted "Early_return"));
  let plain_bound = text_of_definition (try_fn2 (node (Block [ node (Let { pattern = node (Binding "y"); bound = variable "x" }); node (Expression_statement (ok_of (variable "y"))) ]))) in
  check "a bound value with no `?` is a plain let" (contains_text plain_bound "let y = x in");
  (* `if c { x? }`, a statement: lifted to a Try of `{}`, bound with let*. *)
  let if_statement then_statements =
    try_fn2
      (node
         (Block
            [ node (Expression_statement (node (If { condition = variable "c"; then_branch = node (Block then_statements); else_branch = None })));
              node (Expression_statement (ok_of (variable "x"))) ]))
  in
  let statement_lifted = text_of_definition (if_statement [ node (Expression_statement (node (Try_or_return (variable "x")))) ]) in
  check "a statement if's `?` lifts the if to a Try of {}, bound with let*"
    (contains_text statement_lifted "let* () = (if c then" && contains_text statement_lifted "else Ok ()) in"
    && not (contains_text statement_lifted "Early_return"));
  let plain_if = text_of_definition (if_statement [ node (Expression_statement (variable "x")) ]) in
  check "near miss: a statement if with no `?` is no let*" (not (contains_text plain_if "let* ()"));
  (* A lifted branch ending in a statement, not a value, gives `Ok ()`. *)
  let ends_ok text = contains_text text "Ok ()\nend)\nelse Ok ()) in" in
  let assigned_last =
    text_of_definition
      (try_fn2
         (node
            (Block
               [ declare "$n" (variable "x");
                 node (Expression_statement (node (If { condition = variable "c"; then_branch = node (Block [ assign "$n" (node (Try_or_return (variable "x"))) ]); else_branch = None })));
                 node (Expression_statement (ok_of (variable "$n"))) ])))
  in
  check "a statement if's branch ending in an assignment is `Ok ()`" (ends_ok assigned_last);
  let discarded_last = text_of_definition (if_statement [ node (Let { pattern = node Wildcard; bound = node (Try_or_return (variable "x")) }) ]) in
  check "a statement if's branch ending in `_ = x?` is `Ok ()`" (ends_ok discarded_last);
  (* Loops as tail-recursive local functions (loops.ml). *)
  let while_loop condition body = node (While { condition; body = node (Block body) }) in
  let let_of name value = node (Let { pattern = node (Binding name); bound = value }) in
  let loop_fn body = text_of_definition (function_definition ~result:(node (Type_apply { constructor = "Try"; arguments = [ u8; u8 ] })) "g" "x" (node (Block body))) in
  let early =
    loop_fn
      [ declare "$y" (variable "x");
        while_loop (variable "c")
          [ node (Expression_statement (node (If { condition = variable "d"; then_branch = node (Block [ node (Return (ok_of (variable "$y"))) ]); else_branch = None })));
            assign "$y" (variable "z") ];
        node (Expression_statement (ok_of (variable "$y"))) ]
  in
  check "a loop with an early return is a local function, no ref, no exception"
    (contains_text early "let rec loop_1 y =" && contains_text early "loop_1 y" && not (contains_text early "ref") && not (contains_text early "Early_return"));
  let two = loop_fn [ declare "$y" (variable "x"); declare "$z" (variable "x"); while_loop (variable "c") [ assign "$y" (variable "$z"); assign "$z" (variable "$y") ]; node (Expression_statement (ok_of (variable "$z"))) ] in
  check "two carried vars are both parameters" (contains_text two "let rec loop_1 y z =");
  check "a var read after the loop is read in the continuation" (contains_text two "else (Ok (z))");
  let read_inside_named name = loop_fn [ declare "$y" (variable "x"); let_of name (variable "x"); while_loop (variable "c") [ assign "$y" (variable name) ]; node (Expression_statement (ok_of (variable "$y"))) ] in
  check "a Roc loop_1 read inside the loop: the local function is loop_1'"
    (let t = read_inside_named "loop_1" in contains_text t "let rec loop_1' y =" && contains_text t "loop_1' y" && not (contains_text t "let rec loop_1 "));
  check "a Roc w there: loop_1" (let t = read_inside_named "w" in contains_text t "let rec loop_1 y =" && not (contains_text t "loop_1'"));
  let read_inside = loop_fn [ declare "$y" (variable "x"); let_of "w" (variable "x"); while_loop (variable "c") [ assign "$y" (variable "w") ]; node (Expression_statement (ok_of (variable "$y"))) ] in
  check "a value only read inside is no parameter" (contains_text read_inside "let rec loop_1 y =");
  let escaping =
    loop_fn
      [ declare "$y" (variable "x");
        while_loop (variable "c") [ assign "$y" (variable "z") ];
        node (Expression_statement (node (Lambda { parameters = [ node (Binding "q") ]; body = variable "$y" })));
        node (Expression_statement (ok_of (variable "$y"))) ]
  in
  check "a loop whose state escapes into a lambda is no local function" (not (contains_text escaping "let rec loop_1"));
  (* A shape two types share: the one the function's annotation names. *)
  let two_places = { (imported [ ("Ast.Where", [ "column"; "line" ]); ("Lexer.TokenPlace", [ "column"; "line" ]) ]) with current_definition = { (Translate.fresh_definition_state ()) with annotation_types = [ "Ast.Where" ] } } in
  check "the annotation settles a shared shape"
    (Option.map (fun r -> r.Translate.roc_name) (Translate.record_alias two_places where_shape) = Some "Ast.Where");
  check "an annotation naming neither leaves it unsettled"
    (Translate.record_alias { two_places with current_definition = { two_places.current_definition with annotation_types = [ "Other.Thing" ] } } where_shape = None);
  let nested_lift =
    let environment = environment () in
    let d =
      try_fn2
        (node
           (Block
              [ node (Expression_statement
                  (node (Match { scrutinee = variable "w"; branches = [ { pattern = node Wildcard; guard = None; body =
                    node (Block
                      [ node (Let { pattern = node (Binding "init");
                                    bound = node (Match { scrutinee = variable "v"; branches = [ { pattern = node Wildcard; guard = None; body =
                                      node (Block [ node (Let { pattern = node (Binding "parsed"); bound = node (Try_or_return (variable "x")) }); node (Expression_statement (ok_of (variable "parsed"))) ]) } ] }) });
                        node (Expression_statement (variable "init")) ]) } ] }))) ]))
    in
    ignore (Translate.definition environment d);
    kinds environment
  in
  check "a nested lifted value's `?`" (nested_lift = []);
  (* A derived equality lives in its type's declaring module. *)
  check "a cut-over module's derived equality is equality.ml's" (Equality.reference ~cut_over:[ "Lex" ] ~from:(Equality.Module "M") (Names.of_renames (Hashtbl.create 1)) "Lex.Break" = "Equality.break_is_eq");
  check "a generated module's is that module's" (Equality.reference ~cut_over:[] ~from:(Equality.Module "M") (Names.of_renames (Hashtbl.create 1)) "Lex.Break" = "Lex.break_is_eq");
  check "in its own module it needs no qualifier" (Equality.reference ~cut_over:[] ~from:(Equality.Module "Lex") (Names.of_renames (Hashtbl.create 1)) "Lex.Break" = "break_is_eq");
  (* A union shape resolves only to a declared union whose payloads agree. *)
  let label_module =
    { module_name = "A"; definitions = []; expects = 0; imports = [];
      type_declarations =
        [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Label"; type_parameters = [];
            definition = node (Type_tag_union [ { tag_name = "Named"; payload_types = [ node (Type_name "U64") ] }; { tag_name = "Unlabelled"; payload_types = [] } ]) } ] }
  in
  let label_declared = Equality.declared_types [ label_module ] in
  let label_shape payload = Checked_type.Tag_union { tags = [ ("Named", [ Checked_type.Named payload ]); ("Unlabelled", []) ]; union_is_open = false } in
  check "a shape whose payloads agree resolves" (Equality.resolve label_declared (label_shape "U64") = Some "A.Label");
  check "a shape whose payloads differ (Named(Str)) does not" (Equality.resolve label_declared (label_shape "Str") = None);
  (* A local Result whose error is one bare tag is an option. *)
  let optional = "[Err([NotStatic]), Ok(Str)]" in
  let ok_call = node ~line:11 (Call { callee = node (Tag "Ok"); arguments = [ variable "s" ] }) in
  let err_call = node ~line:12 (Call { callee = node (Tag "Err"); arguments = [ node (Tag "NotStatic") ] }) in
  check "Ok x of an optional result is Some x" (text_of ~types:[ (11, optional) ] ok_call = "Some (s)");
  check "Err Tag of an optional result is None" (text_of ~types:[ (12, optional) ] err_call = "None");
  check "Ok x of a Result with a payload-carrying error stays Ok"
    (text_of ~types:[ (11, "[Err([Refused(Str)]), Ok(Str)]") ] ok_call = "Ok (s)");
  check "Ok x of a Result with two error tags stays Ok"
    (text_of ~types:[ (11, "[Err([A, B]), Ok(Str)]") ] ok_call = "Ok (s)");
  (* The review's findings. *)
  let union_decl ?(payload = []) name tags =
    { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = name; type_parameters = [];
      definition = node (Type_tag_union (List.map (fun t -> { tag_name = t; payload_types = payload }) tags)) }
  in
  let module_with name decls = { module_name = name; definitions = []; expects = 0; imports = []; type_declarations = decls } in
  let two_owners = Equality.declared_types [ module_with "A" [ union_decl "Mode" [ "On"; "Off" ] ]; module_with "B" [ union_decl "Mode" [ "On"; "Off" ] ] ] in
  (* Payload records (payload_records.ml). *)
  let binding_union =
    { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Binding"; type_parameters = [];
      definition = node (Type_tag_union [ { tag_name = "Plain"; payload_types = [] }; { tag_name = "Patterned"; payload_types = [ node (Type_record [ { field_name = "items"; field_type = u8 } ]) ] } ]) }
  in
  let payload_module = module_with "A" [ binding_union ] in
  let held_by ?(type_text = "A.Binding") ?(user_module = payload_module) ?(others = []) ?(seen_by = fun m -> [ m ]) pattern =
    let index =
      Checked_types.index
        [ { Checked_types.category = Checked_types.Pattern; tag = "test"; span = Some { Span.start = { line = 50; column = 1 }; stop = { line = 50; column = 2 } };
            type_text } ]
    in
    let user = { definition_span = None; definition_name = "f"; annotation = None;
                 definition_value = node (Lambda { parameters = [ node ~line:50 pattern ]; body = variable "x" }) } in
    let run = (user_module, index, [ user ]) :: List.map (fun m -> (m, (Hashtbl.create 1 : Checked_types.index), [])) others in
    snd (Payload_records.name plain_names ~cut_over:[] ~seen_by ~declared:(Equality.declared_types (List.map (fun (m, _, _) -> m) run)) run)
  in
  check "a payload a pattern binds whole is a record of its own, union_tag"
    (held_by (Tag_pattern { tag = "Patterned"; payloads = [ node (Binding "p") ] }) = [ ({ Payload_records.union = "A.Binding"; tag = "Patterned" }, "A.binding_patterned") ]);
  check "near miss: a record pattern of it names nothing"
    (held_by (Tag_pattern { tag = "Patterned"; payloads = [ node (Record_pattern [ ("items", node (Binding "i")) ]) ] }) = []);
  (* A union met by its shape is resolved among the modules its user sees
     (imports.ml): C imports A, and B, which C doesn't import, declares a
     twin of A's Binding. *)
  let twin_module = module_with "B" [ binding_union ] in
  let by_shape seen =
    held_by ~type_text:"[Patterned({ items : U8 }), Plain]" ~user_module:(module_with "C" []) ~others:[ payload_module; twin_module ]
      ~seen_by:(fun _ -> seen) (Tag_pattern { tag = "Patterned"; payloads = [ node (Binding "p") ] })
  in
  check "a union met by its shape is the one its module sees, B's twin unseen"
    (List.map (fun ((h : Payload_records.held), _) -> h.union) (by_shape [ "C"; "A" ]) = [ "A.Binding" ]);
  check "near miss: seeing both twins, the shape has no one owner and nothing is held" (by_shape [ "C"; "A"; "B" ] = []);
  (* A record alias of another record is that record (record_alias). *)
  let block_decl = { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Block"; type_parameters = [];
                     definition = node (Type_record [ { field_name = "scoping"; field_type = u8 } ]) } in
  let program_decl = { block_decl with type_name = "Program"; definition = node (Type_name "M.Block") } in
  let alias_environment = { (environment ()) with equality_declared = Equality.declared_types [ module_with "M" [ block_decl; program_decl ] ]; record_aliases = [ ("Block", [ "scoping" ]) ] } in
  check "M.Program, an alias of M.Block, is M.Block's record"
    (match Translate.record_alias alias_environment (Checked_type.Named "M.Program") with Some r -> r.roc_name = "M.Block" | None -> false);
  check "near miss: M.Block is itself"
    (match Translate.record_alias alias_environment (Checked_type.Named "M.Block") with Some r -> r.roc_name = "M.Block" | None -> false);
  (* A tag's union among the modules its module sees (visible_modules). *)
  let on_tag = node ~line:40 (Tag "On") in
  let seeing modules = { (environment ~types:[ (40, "[Off, On]") ] ()) with equality_declared = Equality.declared_in ~modules two_owners } in
  check "a tag of a shape two modules declare is the one its module sees"
    (Translate.expression_union (seeing [ "C"; "A" ]) on_tag = Some "A.Mode");
  check "near miss: seeing both, it is neither" (Translate.expression_union (seeing [ "C"; "A"; "B" ]) on_tag = None);
  let tags_of_names ts = List.map (fun t -> { tag_name = t; payload_types = [] }) ts in
  check "two declared unions of one shape: no owner, ambiguous"
    (Equality.union_owner two_owners ~module_name:"C" (tags_of_names [ "On"; "Off" ]) = Equality.Ambiguous [ "A.Mode"; "B.Mode" ]);
  check "one declared union of the shape owns it"
    (Equality.union_owner (Equality.declared_types [ module_with "A" [ union_decl "Mode" [ "On"; "Off" ] ] ]) ~module_name:"C" (tags_of_names [ "Off"; "On" ]) = Equality.Owned_by "A.Mode");
  let named_union = node (Type_tag_union (tags_of_names [ "On"; "Off" ])) in
  let annotated = { module_name = "C"; type_declarations = []; expects = 0; imports = [];
                    definitions = [ { definition_span = None; definition_name = "f"; annotation = Some (node (Type_function { parameters = [ u8 ]; result = named_union })); definition_value = variable "x" } ] } in
  let _, _, ambiguous = Anonymous_types.name_types ~declared:two_owners plain_names annotated in
  check "an annotation's union two modules declare is refused as ambiguous" (List.length ambiguous = 1);
  (* A record field's union an earlier module owns is that union, named nowhere new. *)
  let record_decl name fields =
    { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = name; type_parameters = [];
      definition = node (Type_record (List.map (fun (f, t) -> { field_name = f; field_type = t }) fields)) }
  in
  let holder = module_with "C" [ record_decl "Holder" [ ("mode", named_union) ] ] in
  let owned_m, owned_added, _ =
    Anonymous_types.name_types ~declared:(Equality.declared_types [ module_with "A" [ union_decl "Mode" [ "On"; "Off" ] ] ]) plain_names holder
  in
  check "a field's union an earlier module owns is that union"
    (owned_added = []
    && (match (List.hd owned_m.type_declarations).definition.shape with
        | Type_record [ { field_type = { shape = Type_name "A.Mode"; _ }; _ } ] -> true
        | _ -> false));
  (* A record in a field: a declared record of its fields and types owns it;
     else one name for its shape, however many fields hold it. *)
  let place = node (Type_record [ { field_name = "line"; field_type = u8 }; { field_name = "column"; field_type = u8 } ]) in
  let span_module = module_with "C" [ record_decl "Span" [ ("first", place); ("past", place) ] ] in
  let span_fields m = match (List.hd m.type_declarations).definition.shape with Type_record fs -> List.map (fun f -> f.field_type.shape) fs | _ -> [] in
  let owned_span, owned_span_added, _ =
    Anonymous_types.name_types ~declared:(Equality.declared_types [ module_with "L" [ record_decl "Place" [ ("column", u8); ("line", u8) ] ] ]) plain_names span_module
  in
  check "a field's record a declared record of its fields owns is that record"
    (owned_span_added = [] && span_fields owned_span = [ Type_name "L.Place"; Type_name "L.Place" ]);
  let guarded = module_with "C" [ record_decl "Guarded" [ ("guards", node (Type_apply { constructor = "List"; arguments = [ place ] })) ] ] in
  let owned_guards, owned_guards_added, _ =
    Anonymous_types.name_types ~declared:(Equality.declared_types [ module_with "L" [ record_decl "Place" [ ("column", u8); ("line", u8) ] ] ]) plain_names guarded
  in
  check "a field's list of records a declared record owns is a list of that record"
    (owned_guards_added = []
    && (match span_fields owned_guards with [ Type_apply { constructor = "List"; arguments = [ { shape = Type_name "L.Place"; _ } ] } ] -> true | _ -> false));
  let unowned_span, unowned_added, _ = Anonymous_types.name_types plain_names span_module in
  check "near miss: an unowned field record gets one name for its shape"
    (List.map (fun d -> d.type_name) unowned_added = [ "span_first" ] && span_fields unowned_span = [ Type_name "C.span_first"; Type_name "C.span_first" ]);
  (* An annotation's record, and a union's payload record, a declared record
     of its fields and types owns is that record (Roc's records are
     structural: KavaOwnershipWalk passes owned_append's `name` on to
     KavaOwnershipNames.name_assigned). *)
  let declared_place = Equality.declared_types [ module_with "L" [ record_decl "Place" [ ("column", u8); ("line", u8) ] ] ] in
  let annotated_with t = { (module_with "C" []) with definitions = [ { definition_span = None; definition_name = "f"; annotation = Some (node (Type_function { parameters = [ t ]; result = u8 })); definition_value = variable "x" } ] } in
  let parameter_of (m : roc_module) = match m.definitions with [ { annotation = Some { shape = Type_function { parameters = [ p ]; _ }; _ }; _ } ] -> Some p.shape | _ -> None in
  let owned_argument, owned_argument_added, _ = Anonymous_types.name_types ~declared:declared_place plain_names (annotated_with place) in
  check "an annotation's record a declared record owns is that record" (owned_argument_added = [] && parameter_of owned_argument = Some (Type_name "L.Place"));
  let other_types = node (Type_record [ { field_name = "line"; field_type = node (Type_name "Str") }; { field_name = "column"; field_type = u8 } ]) in
  let unowned_argument, unowned_argument_added, _ = Anonymous_types.name_types ~declared:declared_place plain_names (annotated_with other_types) in
  check "near miss: one of the same fields, other types, is named for its place"
    (List.map (fun d -> d.type_name) unowned_argument_added = [ "f_argument" ] && parameter_of unowned_argument = Some (Type_name "C.f_argument"));
  let visits = node (Type_tag_union [ { tag_name = "Visits"; payload_types = [ place ] }; { tag_name = "NoVisit"; payload_types = [] } ]) in
  let _, payload_added, _ = Anonymous_types.name_types ~declared:declared_place plain_names (annotated_with visits) in
  check "a union's payload record a declared record owns is that record, never an inline record"
    (match payload_added with
     | [ { definition = { shape = Type_tag_union [ { payload_types = [ { shape = Type_name "L.Place"; _ } ]; _ }; _ ]; _ }; _ } ] -> true
     | _ -> false);
  let _, inline_added, _ = Anonymous_types.name_types plain_names (annotated_with visits) in
  check "near miss: an unowned payload record stays the tag's own"
    (match inline_added with
     | [ { definition = { shape = Type_tag_union [ { payload_types = [ { shape = Type_record _; _ } ]; _ }; _ ]; _ }; _ } ] -> true
     | _ -> false);
  check "near miss: an unowned field union is named record_field"
    (List.map (fun d -> d.type_name) ((fun (_, added, _) -> added) (Anonymous_types.name_types plain_names holder)) = [ "holder_mode" ]);
  (* Two imported records of one field names: the one whose field types are
     the checked record's (translate.ml's record_alias). *)
  let two_shapes =
    { (environment ()) with
      imported_aliases = [ ("A.Named", [ "name"; "shape" ]); ("B.Alias", [ "name"; "shape" ]) ];
      equality_declared =
        Equality.declared_types
          [ module_with "A" [ record_decl "Named" [ ("name", node (Type_name "Str")); ("shape", u8) ] ];
            module_with "B" [ record_decl "Alias" [ ("name", node (Type_name "Str")); ("shape", node (Type_name "Str")) ] ] ] }
  in
  let checked_record shape = Checked_type.Record { fields = [ ("name", Checked_type.Named "Str"); ("shape", Checked_type.Named shape) ]; record_is_open = false } in
  check "two records of one shape: the one whose field types agree"
    (Option.map (fun r -> r.Translate.roc_name) (Translate.record_alias two_shapes (checked_record "U8")) = Some "A.Named");
  let own_and_imported =
    { (environment ()) with
      record_aliases = [ ("Proved", [ "parameters"; "site" ]) ];
      imported_aliases = [ ("B.Contracted", [ "parameters"; "site" ]) ];
      equality_declared =
        Equality.declared_types
          [ module_with "M" [ record_decl "Proved" [ ("site", u8); ("parameters", node (Type_name "Str")) ] ];
            module_with "B" [ record_decl "Contracted" [ ("site", u8); ("parameters", node (Type_name "U64")) ] ] ] }
  in
  let site_record parameters = Checked_type.Record { fields = [ ("parameters", Checked_type.Named parameters); ("site", Checked_type.Named "U8") ]; record_is_open = false } in
  check "this module's alias of the field names yields to another module's whose types agree"
    (Option.map (fun r -> r.Translate.roc_name) (Translate.record_alias own_and_imported (site_record "U64")) = Some "B.Contracted");
  check "near miss: this module's alias whose types agree stands"
    (Option.map (fun r -> r.Translate.roc_name) (Translate.record_alias own_and_imported (site_record "Str")) = Some "M.Proved");
  check "resolve: two records of one field names, the one whose types agree"
    (Equality.resolve two_shapes.equality_declared (checked_record "U8") = Some "A.Named");
  (* One rule decides a record's owner (Equality.owning_record), for a
     checked record and a written one alike: names and types together. *)
  let one_named = Equality.declared_types [ module_with "A" [ record_decl "Named" [ ("name", node (Type_name "Str")); ("shape", u8) ] ] ] in
  check "resolve: a record whose names match one declaration and whose types match none is unowned"
    (Equality.resolve one_named (checked_record "F64") = None);
  check "near miss: resolve, the same names with the types agreeing"
    (Equality.resolve one_named (checked_record "U8") = Some "A.Named");
  let written shape : Syntax.record_field_type list = [ { field_name = "name"; field_type = node (Type_name "Str") }; { field_name = "shape"; field_type = node (Type_name shape) } ] in
  check "record_owner: the same record written, by the same rule, unowned"
    (Equality.record_owner one_named ~module_name:"A" (written "F64") = Equality.Unowned);
  check "near miss: record_owner, the types agreeing"
    (Equality.record_owner one_named ~module_name:"A" (written "U8") = Equality.Owned_by "A.Named");
  check "near miss: field types neither has leave it undecided"
    (Translate.record_alias two_shapes (checked_record "F64") = None);
  (* Duplicate unions (duplicate_unions.ml): a later module's declared union
     of an earlier union's shape is that union; its uses are renamed. *)
  let hold_user = { (module_with "S" [ union_decl "Hold" [ "Shared"; "Owned" ] ]) with
                    imports = [ "P" ];
                    definitions = [ { definition_span = None; definition_name = "f"; annotation = Some (node (Type_function { parameters = [ node (Type_name "Hold") ]; result = u8 })); definition_value = variable "x" } ] } in
  let owner_module = module_with "P" [ union_decl "parameter_hold" [ "Owned"; "Shared" ] ] in
  let earlier = Equality.declared_types [ owner_module ] in
  let merge_into ?(cut_over = []) ?(imports_of = fun _ -> []) ?(earlier_modules = [ "P" ]) ?(declared = earlier) m =
    Duplicate_unions.merge_module ~cut_over ~imports_of ~earlier_modules ~declared ~merges_so_far:[] m
  in
  let merged, merges = merge_into hold_user in
  check "a declared union of an earlier union's shape merges into it"
    (merges = [ { Duplicate_unions.merged = "S.Hold"; owner = "P.parameter_hold" } ] && merged.type_declarations = []);
  check "a merged union's written uses are the earlier type"
    (match merged.definitions with
     | [ { annotation = Some { shape = Type_function { parameters = [ { shape = Type_name "P.parameter_hold"; _ } ]; _ }; _ }; _ } ] -> true
     | _ -> false);
  let _, payload_merges =
    merge_into ~declared:(Equality.declared_types [ module_with "P" [ union_decl ~payload:[ node (Type_name "Str") ] "parameter_hold" [ "Owned"; "Shared" ] ] ])
      (module_with "S" [ union_decl ~payload:[ node (Type_name "U64") ] "Hold" [ "Shared"; "Owned" ] ])
  in
  check "near miss: the same tags with other payload types don't merge" (payload_merges = []);
  let _, cut_over_merges = merge_into ~cut_over:[ "S" ] hold_user in
  check "near miss: a cut-over module's union doesn't merge" (cut_over_merges = []);
  let _, cyclic_merges = merge_into ~imports_of:(fun m -> if m = "P" then [ "S" ] else []) hold_user in
  check "near miss: an earlier union whose module imports the later one doesn't own it" (cyclic_merges = []);
  let _, transitive_merges = merge_into ~imports_of:(fun m -> if m = "P" then [ "Q" ] else if m = "Q" then [ "S" ] else []) hold_user in
  check "near miss: nor one whose module imports it through another" (transitive_merges = []);
  let _, importer_merges = merge_into ~earlier_modules:[ "P"; "T" ] ~imports_of:(fun m -> if m = "T" then [ "S" ] else []) hold_user in
  check "near miss: a union of a module an earlier module imports doesn't merge" (importer_merges = []);
  (* Nominal types are types of their own: neither side of a merge. *)
  let nominal d = { d with type_kind = Nominal } in
  let _, nominal_merges =
    merge_into { hold_user with type_declarations = [ nominal (union_decl "Hold" [ "Shared"; "Owned" ]) ] }
  in
  check "near miss: a nominal union of an earlier union's shape stays apart" (nominal_merges = []);
  let _, nominal_owner_merges =
    merge_into ~declared:(Equality.declared_types [ module_with "P" [ nominal (union_decl "Hold" [ "Owned"; "Shared" ]) ] ]) hold_user
  in
  check "near miss: an alias of a nominal union's shape doesn't merge into it" (nominal_owner_merges = []);
  let _, generic_merges =
    merge_into { hold_user with type_declarations = [ { (union_decl "Hold" [ "Shared"; "Owned" ]) with type_parameters = [ "a" ] } ] }
  in
  check "near miss: a union with type parameters doesn't merge" (generic_merges = []);
  let _, ambiguous_merges =
    merge_into ~earlier_modules:[ "P"; "Q" ]
      ~declared:(Equality.declared_types [ owner_module; module_with "Q" [ union_decl "Hold" [ "Owned"; "Shared" ] ] ])
      hold_user
  in
  check "near miss: a shape two earlier unions have doesn't merge" (ambiguous_merges = []);
  let later_user = { (module_with "R" []) with
                     definitions = [ { definition_span = None; definition_name = "g"; annotation = Some (node (Type_name "S.Hold")); definition_value = variable "x" } ] } in
  let later, _ =
    Duplicate_unions.merge_module ~cut_over:[] ~imports_of:(fun _ -> []) ~earlier_modules:[] ~declared:[] ~merges_so_far:merges later_user
  in
  check "a later module's use of the merged union is the earlier type, and it imports the owner"
    ((match later.definitions with [ { annotation = Some { shape = Type_name "P.parameter_hold"; _ }; _ } ] -> true | _ -> false)
     && List.mem "P" later.imports);
  let checked_index : Checked_types.index = Hashtbl.create 1 in
  let a_span = { Span.start = { line = 1; column = 1 }; stop = { line = 1; column = 2 } } in
  let b_span = { Span.start = { line = 2; column = 1 }; stop = { line = 2; column = 2 } } in
  Hashtbl.replace checked_index a_span [ { Checked_types.typed_category = Checked_types.Expression; checked = Checked_type.Named "S.Hold" } ];
  Hashtbl.replace checked_index b_span [ { Checked_types.typed_category = Checked_types.Expression; checked = Checked_type.parse "List(S.Hold)" } ];
  Duplicate_unions.rename_checked merges checked_index;
  check "a merged union's checked uses are the earlier type"
    (Checked_types.expression_type checked_index a_span = Some (Checked_type.Named "P.parameter_hold"));
  check "and inside another type (List(S.Hold))"
    (Checked_types.expression_type checked_index b_span = Some (Checked_type.parse "List(P.parameter_hold)"));
  (* The run's entry: a merge renames the declarations a later merge reads.
     S's Wrap holds S.Hold, which merges into P.parameter_hold; R's Wrap
     holds P.parameter_hold, so it is S's Wrap only once S's is renamed. *)
  let wrap_decl hold = union_decl ~payload:[ node (Type_name hold) ] "Wrap" [ "Held" ] in
  let run_modules =
    [ owner_module;
      { (module_with "S" [ union_decl "Hold" [ "Shared"; "Owned" ]; wrap_decl "Hold" ]) with imports = [ "P" ] };
      { (module_with "R" [ wrap_decl "P.parameter_hold" ]) with imports = [ "P" ] } ]
  in
  let _, run_merges =
    Duplicate_unions.merge_run ~cut_over:[] ~name_own:(fun ~declared:_ _ -> ((), []))
      (List.map (fun m -> (m, (Hashtbl.create 1 : Checked_types.index))) run_modules)
  in
  check "a later merge reads the earlier modules' declarations as renamed"
    (run_merges = [ { Duplicate_unions.merged = "S.Hold"; owner = "P.parameter_hold" }; { merged = "R.Wrap"; owner = "S.Wrap" } ]);
  (* main.ml's second merge, after the local records: only a merge with a
     local union on either side (`is_allowed`). *)
  let _, local_merges =
    merge_into ~declared:earlier hold_user
  in
  let local_allowed merge = List.mem merge.Duplicate_unions.owner [ "P.parameter_hold" ] in
  let _, allowed_merges =
    Duplicate_unions.merge_module ~is_allowed:local_allowed ~cut_over:[] ~imports_of:(fun _ -> []) ~earlier_modules:[ "P" ] ~declared:earlier
      ~merges_so_far:[] hold_user
  in
  check "the second merge makes a merge whose owner is a local union" (allowed_merges = local_merges && allowed_merges <> []);
  let _, refused_merges =
    Duplicate_unions.merge_module ~is_allowed:(fun _ -> false) ~cut_over:[] ~imports_of:(fun _ -> []) ~earlier_modules:[ "P" ] ~declared:earlier
      ~merges_so_far:[] hold_user
  in
  check "near miss: two unions neither of them local stay apart in the second merge" (refused_merges = []);
  (* The second merge's owners are only modules the merged one sees
     (owners_seen_only, by imports.ml's rule): S imports nothing here, so
     P's union is no owner of S's. *)
  let second_merge ~owners_seen_only ~imports_of =
    snd (Duplicate_unions.merge_module ~owners_seen_only ~cut_over:[] ~imports_of ~earlier_modules:[ "P" ] ~declared:earlier ~merges_so_far:[] hold_user)
  in
  let s_through_q_to_p m = if m = "S" then [ "Q" ] else if m = "Q" then [ "P" ] else [] in
  check "owners_seen_only: an owner in a module S doesn't import doesn't merge" (second_merge ~owners_seen_only:true ~imports_of:(fun _ -> []) = []);
  check "near miss: without owners_seen_only, it merges" (second_merge ~owners_seen_only:false ~imports_of:(fun _ -> []) = local_merges);
  check "near miss: with it, an owner S imports through Q merges"
    (second_merge ~owners_seen_only:true ~imports_of:s_through_q_to_p = [ { Duplicate_unions.merged = "S.Hold"; owner = "P.parameter_hold" } ]);
  (* The rule itself (imports.ml). *)
  check "Imports.seen_by: the module first, then what it imports, directly or through others"
    (Imports.seen_by ~imports_of:s_through_q_to_p "S" = [ "S"; "Q"; "P" ]);
  check "near miss: a cycle ends the walk" (Imports.seen_by ~imports_of:(fun m -> if m = "S" then [ "Q" ] else [ "S" ]) "S" = [ "S"; "Q" ]);
  check "Imports.outside_run: the seen modules the run doesn't hold"
    (Imports.outside_run ~in_run:(fun m -> m <> "P") ~imports_of:s_through_q_to_p "S" = [ "P" ]);
  check "near miss: none when the run holds them all" (Imports.outside_run ~in_run:(fun _ -> true) ~imports_of:s_through_q_to_p "S" = []);
  (* A twin named past the run's imports: M imports only Parser, outside the
     run, and names its own record of Ast.Program's shape. *)
  let program_record name = { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = name; type_parameters = [];
                              definition = node (Type_record [ { field_name = "body"; field_type = u8 } ]) } in
  let ast_declared = Equality.declared_types [ module_with "Ast" [ program_record "Program" ] ] in
  let parser_user imports = { (module_with "M" []) with imports } in
  let twins ?(in_run = fun m -> m <> "Parser") imports =
    Imports.twins_past_the_run ~in_run ~imports_of:(fun m -> if m = "M" then imports else []) ~declared:ast_declared (parser_user imports) [ program_record "parsed_program" ]
  in
  check "a twin of an unseen type, past a module outside the run, stops the run saying why"
    (match twins [ "Parser" ] with [ line ] -> contains_text line "the shape of Ast.Program" && contains_text line "reach Parser, outside the run" | _ -> false);
  check "near miss: none when M imports Ast" (twins [ "Parser"; "Ast" ] = []);
  check "near miss: none when the run holds Parser (its imports are followed)" (twins ~in_run:(fun _ -> true) [ "Parser" ] = []);
  (* Generalized lambdas (generalized_lambdas.ml): `is_bound = |met| met.role
     == Bound`, typed from its read's instance `S.Use -> Bool`. *)
  let use_module =
    module_with "S"
      [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Use"; type_parameters = [];
          definition = node (Type_record [ { field_name = "role"; field_type = node (Type_name "Role") } ]) };
        union_decl "Role" [ "Read"; "Bound" ] ]
  in
  let lambda_index lines =
    Checked_types.index
      (List.map
         (fun (line, category, text) ->
           { Checked_types.category; tag = "test"; span = Some { Span.start = { line; column = 1 }; stop = { line; column = 2 } }; type_text = text })
         lines)
  in
  let generalized_block ~reads =
    let met_read = node ~line:4 (Variable { qualifier = None; base = "met" }) in
    let role = node ~line:5 (Field_access { record = met_read; field = "role" }) in
    let bound_tag = node ~line:6 (Tag "Bound") in
    let lambda = node ~line:2 (Lambda { parameters = [ node ~line:3 (Binding "met") ]; body = node ~line:7 (Binary { operator = Equal; left = role; right = bound_tag }) }) in
    let binder = node ~line:1 (Binding "is_bound") in
    node (Block (node (Let { pattern = binder; bound = lambda }) :: List.map (fun line -> node (Expression_statement (node ~line (Variable { qualifier = None; base = "is_bound" })))) reads))
  in
  let open_types reads_types =
    [ (1, Checked_types.Pattern, "{ role: [Bound, ..c], .. } -> Bool where [c.is_eq : c, c -> Bool]");
      (5, Checked_types.Expression, "[Bound, ..c] where [c.is_eq : c, c -> Bool]");
      (6, Checked_types.Expression, "[Bound, ..c] where [c.is_eq : c, c -> Bool]") ]
    @ reads_types
  in
  let retyped ~reads reads_types =
    let index = lambda_index (open_types reads_types) in
    let refusals = Refusal.collector () in
    let definition = { definition_span = None; definition_name = "f"; annotation = None; definition_value = generalized_block ~reads } in
    Generalized_lambdas.retype ~index ~declared:(Equality.declared_types [ use_module ]) refusals [ definition ];
    (index, Refusal.all refusals)
  in
  let line_span line = { Span.start = { line; column = 1 }; stop = { line; column = 2 } } in
  let index, refused = retyped ~reads:[ 8; 9 ] [ (8, Checked_types.Expression, "S.Use -> Bool"); (9, Checked_types.Expression, "S.Use -> Bool") ] in
  check "a generalized lambda's field and tag are typed from its reads' instance"
    (refused = []
     && Checked_types.expression_type index (line_span 5) = Some (Checked_type.Named "S.Role")
     && Checked_types.expression_type index (line_span 6) = Some (Checked_type.Named "S.Role"));
  let index, refused = retyped ~reads:[ 8; 9 ] [ (8, Checked_types.Expression, "S.Use -> Bool"); (9, Checked_types.Expression, "S.Other -> Bool") ] in
  check "near miss: reads at two instances are refused, nothing rewritten"
    ((match refused with [ { Refusal.kind = Refusal.Generalized_lambda _; _ } ] -> true | _ -> false)
     && Generalized_lambdas.is_generalized (Option.get (Checked_types.expression_type index (line_span 6))));
  (* Closing by the annotation: an open union with exactly a reached union's tags is it. *)
  let role_unions = List.filter (fun (d : Equality.declared) -> d.qualified = "S.Role") (Equality.declared_types [ use_module ]) in
  check "an open union with exactly a reached union's tags is that union"
    (Annotated_unions.closed role_unions (Checked_type.parse "[Bound, Read, ..c] where [c.is_eq : c, c -> Bool]") = Checked_type.Named "S.Role");
  check "near miss: an open union with fewer tags stays open"
    (Generalized_lambdas.is_generalized (Annotated_unions.closed role_unions (Checked_type.parse "[Bound, ..c] where [c.is_eq : c, c -> Bool]")));
  check "near miss: an open union with a tag payload the union lacks stays open"
    (Generalized_lambdas.is_generalized (Annotated_unions.closed role_unions (Checked_type.parse "[Bound(Str), Read, ..c] where [c.is_eq : c, c -> Bool]")));
  let _, refused = retyped ~reads:[] [] in
  check "near miss: a lambda never read is refused" (match refused with [ { Refusal.kind = Refusal.Generalized_lambda _; _ } ] -> true | _ -> false);
  (* A node whose checked type is already closed keeps it, even where a
     rule would give another (the tag at line 6 closed as S.Kept). *)
  let index =
    lambda_index
      (List.filter (fun (line, _, _) -> line <> 6) (open_types [ (8, Checked_types.Expression, "S.Use -> Bool") ])
      @ [ (6, Checked_types.Expression, "S.Kept") ])
  in
  Generalized_lambdas.retype ~index ~declared:(Equality.declared_types [ use_module ]) (Refusal.collector ())
    [ { definition_span = None; definition_name = "f"; annotation = None; definition_value = generalized_block ~reads:[ 8 ] } ];
  check "a node already closed keeps its checked type"
    (Checked_types.expression_type index (line_span 6) = Some (Checked_type.Named "S.Kept"));
  (* Two lambdas, the later calling the earlier: `is_bound = |met| met.role
     == Bound`, then `is_result = |m| is_bound(m)`, read once as S.Use ->
     Bool. Taken last first, is_result's body types the call of is_bound
     (the Call fallback), which is is_bound's one instance. *)
  let two_lambdas =
    let bound_lambda =
      match (generalized_block ~reads:[]).shape with
      | Block [ { shape = Let { bound; _ }; _ } ] -> bound
      | _ -> failwith "the block"
    in
    let call = node ~line:13 (Call { callee = node ~line:12 (Variable { qualifier = None; base = "is_bound" }); arguments = [ node ~line:14 (Variable { qualifier = None; base = "m" }) ] }) in
    let result_lambda = node ~line:11 (Lambda { parameters = [ node ~line:10 (Binding "m") ]; body = call }) in
    node
      (Block
         [ node (Let { pattern = node ~line:1 (Binding "is_bound"); bound = bound_lambda });
           node (Let { pattern = node ~line:15 (Binding "is_result"); bound = result_lambda });
           node (Expression_statement (node ~line:16 (Variable { qualifier = None; base = "is_result" }))) ])
  in
  let two_index =
    lambda_index
      (open_types
         [ (12, Checked_types.Expression, "{ role: [Bound, ..c], .. } -> Bool where [c.is_eq : c, c -> Bool]");
           (15, Checked_types.Pattern, "{ role: [Bound, ..c], .. } -> Bool where [c.is_eq : c, c -> Bool]");
           (16, Checked_types.Expression, "S.Use -> Bool") ])
  in
  let two_refusals = Refusal.collector () in
  Generalized_lambdas.retype ~index:two_index ~declared:(Equality.declared_types [ use_module ]) two_refusals
    [ { definition_span = None; definition_name = "f"; annotation = None; definition_value = two_lambdas } ];
  check "a lambda called by a later one takes its instance from the later one's typed body"
    (Refusal.all two_refusals = [] && Checked_types.expression_type two_index (line_span 6) = Some (Checked_type.Named "S.Role"));
  (* Closing by the annotation, over a definition: `f : Use -> Bool` reaches
     Role through Use's field; a node inside f's span is closed, one outside
     it (line 20) is not. *)
  let annotated_index =
    lambda_index
      [ (11, Checked_types.Expression, "[Bound, Read, ..c] where [c.is_eq : c, c -> Bool]");
        (20, Checked_types.Expression, "[Bound, Read, ..c] where [c.is_eq : c, c -> Bool]") ]
  in
  Annotated_unions.close ~module_name:"S" ~index:annotated_index ~declared:(Equality.declared_types [ use_module ])
    [ { definition_span = Some { Span.start = { line = 10; column = 1 }; stop = { line = 12; column = 2 } };
        definition_name = "f";
        annotation = Some (node (Type_function { parameters = [ node (Type_name "Use") ]; result = node (Type_name "Bool") }));
        definition_value = variable "x" } ];
  check "an open union inside an annotated definition is the union its annotation reaches through a field"
    (Checked_types.expression_type annotated_index (line_span 11) = Some (Checked_type.Named "S.Role"));
  check "near miss: one outside the definition's span stays open"
    (Generalized_lambdas.is_generalized (Option.get (Checked_types.expression_type annotated_index (line_span 20))));
  (* `let rec` from the calls, not from names: kind_is_eq is inside token_kind_is_eq. *)
  let suffix_names = Equality.declared_types [ module_with "L" [ union_decl "Kind" [ "A"; "B" ]; union_decl "TokenKind" [ "C"; "D" ] ] ] in
  (match Equality.functions_text ~cut_over:[] ~from:(Equality.Module "L") plain_names suffix_names [ "L.Kind"; "L.TokenKind" ] with
   | Some text -> check "two equalities that call neither are `let`, not `let rec`" (String.length text > 4 && String.sub text 0 4 = "let " && not (contains_text text "let rec"))
   | None -> check "the equalities are written" false);
  let recursive_names =
    Equality.declared_types [ module_with "L" [ union_decl ~payload:[ node (Type_name "Tree") ] "Tree" [ "Leaf"; "Node" ] ] ]
  in
  (match Equality.functions_text ~cut_over:[] ~from:(Equality.Module "L") plain_names recursive_names [ "L.Tree" ] with
   | Some text -> check "an equality that calls itself is `let rec`" (contains_text text "let rec tree_is_eq")
   | None -> check "the recursive equality is written" false);
  (* Narrowing: the one union that has the tags. *)
  let narrowing_declared = Equality.declared_types [ module_with "A" [ union_decl "Slot" [ "Global"; "Unresolved" ]; union_decl "Other" [ "X" ] ] ] in
  check "a narrowed union is the one declared union with its tags" (Equality.narrowing_of narrowing_declared [ ("Unresolved", []) ] = Some "A.Slot");
  check "a narrowing two unions allow is none"
    (Equality.narrowing_of (Equality.declared_types [ module_with "A" [ union_decl "S" [ "U"; "V" ]; union_decl "T" [ "U"; "W" ] ] ]) [ ("U", []) ] = None);
  (* A cut-over module's same-shaped record is refused (port/cut_over_shapes.txt names it instead). *)
  let where_record = { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Where"; type_parameters = [];
                       definition = node (Type_record [ { field_name = "line"; field_type = u8 }; { field_name = "column"; field_type = u8 } ]) } in
  let equation_environment = { (environment ()) with cut_over = [ "Lex" ]; imported_aliases = [ ("Lex.Place", [ "column"; "line" ]) ] } in
  check "a record a cut-over module declares too is refused"
    (Translate.type_declaration equation_environment where_record = None
     && kinds equation_environment = [ Refusal.Twin_of_cut_over "Lex.Place" ]);
  check "a record no cut-over module has is a plain record"
    (Translate.type_declaration (environment ()) where_record = Some "where = { line : int; column : int }");
  let place_record = { where_record with type_name = "Place" } in
  let repack_environment cut_over =
    { (environment ~types:[ (20, "Lex.Place") ] ()) with
      cut_over;
      record_aliases = [ ("Where", [ "column"; "line" ]) ];
      imported_aliases = [ ("Lex.Place", [ "column"; "line" ]) ];
      equality_declared = Equality.declared_types [ module_with "Lex" [ place_record ]; module_with "M" [ where_record ] ] }
  in
  let place_value = node ~line:20 (Variable { qualifier = None; base = "p" }) in
  check "a same-shaped record of a generated module is repacked"
    (contains_text (Translate.repacked (repack_environment []) ~value:place_value ~expected:(Checked_type.Named "M.Where") "p") "let repacked");
  (* port/cut_over_shapes.txt's groups: cut-over records holding line and column in one `position`. *)
  let group holder = { Cut_over_shapes.holder; grouped_fields = [ "line"; "column" ]; field = "position"; field_type = "L.Place" } in
  let grouped_environment =
    { (environment ~types:[ (50, "L.Token"); (51, "L.Place"); (52, "L.Token"); (53, "L.Token"); (54, "L.Fault") ] ()) with
      cut_over_shapes = { Cut_over_shapes.identities = []; option_unions = []; groups = [ group "L.Token"; group "L.Fault" ] } }
  in
  let read_of line base field = node (Field_access { record = node ~line (Variable { qualifier = None; base }); field }) in
  check "a grouped field is read through its group"
    (Translate.expression grouped_environment (read_of 50 "t" "line") = Some "(t : L.token).position.line");
  let place_of a b = node ~line:51 (Record { base = None; fields = [ { label = "line"; value = a }; { label = "column"; value = b } ] }) in
  check "a position made of one token's line and column is the token's position"
    (Translate.expression grouped_environment (place_of (read_of 52 "t" "line") (read_of 52 "t" "column")) = Some "(t : L.token).position");
  check "a position made of two values' fields is a record"
    (Translate.expression grouped_environment (place_of (read_of 52 "t" "line") (read_of 53 "u" "column"))
     = Some "({ line = (t : L.token).position.line; column = (u : L.token).position.column } : L.place)");
  let fault = node ~line:54 (Record { base = None; fields = [ { label = "why"; value = variable "w" }; { label = "line"; value = read_of 52 "t" "line" }; { label = "column"; value = read_of 52 "t" "column" } ] }) in
  check "a grouped record's fields are built as its group"
    (Translate.expression grouped_environment fault = Some "({ why = w; position = (t : L.token).position } : L.fault)");
  check "a record update of a grouped field is refused"
    (let e = { grouped_environment with refusals = Refusal.collector () } in
     let update = node ~line:50 (Record { base = Some (variable "t"); fields = [ { label = "line"; value = variable "n" } ] }) in
     Translate.expression e update = None && kinds e = [ Refusal.Grouped_field "L.Token" ]);
  let pattern_environment =
    { grouped_environment with
      refusals = Refusal.collector ();
      types =
        Checked_types.index
          [ { Checked_types.category = Checked_types.Pattern; tag = "test"; span = Some { Span.start = { line = 60; column = 1 }; stop = { line = 60; column = 2 } }; type_text = "L.Token" } ] }
  in
  let token_pattern labels = node ~line:60 (Record_pattern (List.map (fun l -> (l, node (Binding l))) labels)) in
  check "a record pattern binding a grouped field is refused"
    (Translate.pattern pattern_environment (token_pattern [ "kind"; "line" ]) = None
     && kinds pattern_environment = [ Refusal.Grouped_field "L.Token" ]);
  check "a record pattern of the holder's other fields is translated"
    (Translate.pattern { pattern_environment with refusals = Refusal.collector () } (token_pattern [ "kind" ]) = Some "({ kind = kind; _ } : L.token)");
  check "a tag's record payload binding a grouped field is refused"
    (let e = { pattern_environment with refusals = Refusal.collector () } in
     ignore (Translate.pattern e (node (Tag_pattern { tag = "Got"; payloads = [ token_pattern [ "column" ] ] })));
     List.mem (Refusal.Grouped_field "L.Token") (kinds e));
  let table = grouped_environment.cut_over_shapes in
  check "a group is found by its fields in any order"
    (Option.map (fun (g : Cut_over_shapes.group) -> g.field) (Cut_over_shapes.group_of_fields table ~holder:"L.Token" [ "column"; "line" ]) = Some "position"
     && Cut_over_shapes.group_of_fields table ~holder:"L.Token" [ "line" ] = None);
  check "a derived equality of a holder is caught" (Cut_over_shapes.holders_among table [ "L.Place"; "L.Fault" ] = [ "L.Fault" ]);
  let declared = [ ("L.Token", [ "kind"; "line"; "column" ]); ("L.Fault", [ "why"; "line"; "column" ]); ("L.Place", [ "line"; "column" ]) ] in
  check "a table that names only declared types and fields has no unused line" (Cut_over_shapes.unused table ~modules:[ "L" ] ~source_modules:[ "L" ] ~declared = []);
  check "a group naming a field its holder lacks is unused"
    (Cut_over_shapes.unused table ~modules:[ "L" ] ~source_modules:[ "L" ] ~declared:[ ("L.Token", [ "kind"; "line" ]); ("L.Fault", [ "why"; "line"; "column" ]); ("L.Place", [ "line"; "column" ]) ] = [ "L.Token:line,column" ]);
  let identity = { Cut_over_shapes.identities = [ { roc_type = "A.Where"; cut_over_type = "L.Place" } ]; groups = []; option_unions = [] } in
  check "an identity naming an undeclared type is unused" (Cut_over_shapes.unused identity ~modules:[ "A"; "L" ] ~source_modules:[ "A"; "L" ] ~declared = [ "A.Where is L.Place" ]);
  check "near miss: an identity of a source module the run doesn't hold is inert (U3's line in a U1+U2 run)"
    (Cut_over_shapes.unused identity ~modules:[ "L" ] ~source_modules:[ "A"; "L" ] ~declared = []);
  let typo_identity = { identity with identities = [ { roc_type = "Ab.Where"; cut_over_type = "L.Place" } ] } in
  check "an identity of a module the source has nowhere (a typo) is unused"
    (Cut_over_shapes.unused typo_identity ~modules:[ "L" ] ~source_modules:[ "A"; "L" ] ~declared = [ "Ab.Where is L.Place" ]);
  (* `is option` lines: each checked, none inert by accident. *)
  let options_table = { Cut_over_shapes.empty with option_unions = [ "Ast.handler" ] } in
  let typo_table = { Cut_over_shapes.empty with option_unions = [ "Asst.handler" ] } in
  check "an `is option` line of a module the run holds is used" (Cut_over_shapes.unused options_table ~modules:[ "Ast" ] ~source_modules:[ "Ast" ] ~declared:[] = []);
  check "near miss: one of a source module the run doesn't hold is inert, as an identity's is"
    (Cut_over_shapes.unused options_table ~modules:[] ~source_modules:[ "Ast" ] ~declared:[] = []);
  check "a typo'd module (`Asst.handler is option`) is unused" (Cut_over_shapes.unused typo_table ~modules:[ "Ast" ] ~source_modules:[ "Ast" ] ~declared:[] = [ "Asst.handler is option" ]);
  let unmet ?(named = [ "handler" ]) ?(option = true) ~cut_over table =
    Cut_over_shapes.option_lines_unmet table ~cut_over ~named_in:(fun m -> if m = "Ast" then named else []) ~is_option:(fun _ -> option)
  in
  check "a cut-over module's named, option-shaped union meets its line" (unmet ~cut_over:[ "Ast" ] options_table = []);
  check "near miss: one the module doesn't name fails it" (unmet ~named:[ "finalizer" ] ~cut_over:[ "Ast" ] options_table = [ "Ast.handler" ]);
  check "near miss: one that is no option-shaped union fails it" (unmet ~option:false ~cut_over:[ "Ast" ] options_table = [ "Ast.handler" ]);
  check "a translated module's line is inert, its type named" (unmet ~option:false ~cut_over:[] options_table = []);
  let where_user = { module_name = "M"; type_declarations = []; expects = 0; imports = [ "A" ];
                     definitions = [ { definition_span = None; definition_name = "f"; definition_value = variable "x"; annotation = Some (node (Type_function { parameters = [ node (Type_name "A.Where") ]; result = u8 })) } ] } in
  let rewritten = Cut_over_shapes.roc_module identity where_user in
  check "a module that uses a renamed type imports the cut-over module" (rewritten.imports = [ "A"; "L" ]);
  check "a module that doesn't keeps its imports" ((Cut_over_shapes.roc_module identity { where_user with definitions = [] }).imports = [ "A" ]);
  check "the renamed type is the cut-over one"
    (match rewritten.definitions with
     | [ { annotation = Some { shape = Type_function { parameters = [ { shape = Type_name "L.Place"; _ } ]; _ }; _ }; _ } ] -> true
     | _ -> false);
  let table_file = Filename.temp_file "cut_over_shapes" ".txt" in
  Out_channel.with_open_bin table_file (fun c -> Out_channel.output_string c "Where is Lexer.TokenPlace\n");
  check "a table line naming an unqualified type is refused"
    (match Cut_over_shapes.read table_file with _ -> false | exception Tool_output.Malformed _ -> true);
  Sys.remove table_file;
  (* A names.txt target OCaml can't bind is refused when the file is read. *)
  let names_file text =
    let file = Filename.temp_file "names" ".txt" in
    Out_channel.with_open_bin file (fun c -> Out_channel.output_string c text);
    let refused = match Names.read file with _ -> false | exception Tool_output.Malformed _ -> true in
    Sys.remove file;
    refused
  in
  check "a names.txt target that is a keyword is refused" (names_file "# a comment\nM.f:$a type\n");
  check "one that is not an identifier is refused" (names_file "M.f:$a state-2\n");
  check "a primed one, which generated names alone take, is refused" (names_file "M.f:$z loop_1'\n");
  check "a target spelled as a generated name (loop_1) is refused" (names_file "M.g:$b loop_1\n");
  check "and tuple_item_2, evaluated_3, tried_1" (names_file "M.g:$b tuple_item_2\n" && names_file "M.g:$b evaluated_3\n" && names_file "M.g:$b tried_1\n");
  check "a plain target and a constructor are read" (not (names_file "M.f:$a type_\nM.g:$b loop\nM.h:$c loop_one\nList.find_first.NotFound No_match\n"));
  (* port/module_names.txt: a Roc module written, and read, as another OCaml module. *)
  let module_names text =
    let file = Filename.temp_file "module_names" ".txt" in
    Out_channel.with_open_bin file (fun c -> Out_channel.output_string c text);
    let read = match Names.read_module_names file with pairs -> Some pairs | exception Tool_output.Malformed _ -> None in
    Sys.remove file;
    read
  in
  check "a module table line is read" (module_names "# a comment\nAst Roc_shaped_ast\n" = Some [ ("Ast", "Roc_shaped_ast") ]);
  check "an OCaml module in lower case is refused" (module_names "Ast roc_shaped_ast\n" = None);
  check "a Roc module named twice is refused" (module_names "Ast Roc_a\nAst Roc_b\n" = None);
  check "two Roc modules written as one OCaml module are refused" (module_names "Ast Roc_a\nParser Roc_a\n" = None);
  let renamed = { (Names.of_renames (Hashtbl.create 1)) with modules = [ ("Ast", "Roc_shaped_ast") ] } in
  check "a target that is a Roc module's own name is found"
    (Names.module_names_taken { renamed with modules = [ ("Ast", "Parser") ] } ~source_modules:[ "Ast"; "Parser" ] = [ ("Ast", "Parser") ]);
  check "near miss: a name no Roc module has is free" (Names.module_names_taken renamed ~source_modules:[ "Ast"; "Parser" ] = []);
  check "a renamed module's OCaml module and file" (Names.ocaml_module renamed "Ast" = "Roc_shaped_ast" && Names.ocaml_file renamed "Ast" = "roc_shaped_ast.ml");
  check "near miss: any other by the plain rule" (Names.ocaml_module renamed "TokenLines" = "Token_lines" && Names.ocaml_file renamed "KavaOwnership" = "kava_ownership.ml");
  check "a type of a renamed module is written in it"
    (Translate.type_text { (environment ()) with names = renamed } (node (Type_name "Ast.Program")) = Some "Roc_shaped_ast.program");
  check "near miss: with no table, the module's own name" (Translate.type_text (environment ()) (node (Type_name "Ast.Program")) = Some "Ast.program");
  check "a call into a renamed module is written to it"
    (match Translate.expression { (environment ()) with names = renamed } (node (Call { callee = node (Variable { qualifier = Some "Ast"; base = "f" }); arguments = [ variable "x" ] })) with
     | Some text -> contains_text text "Roc_shaped_ast.f"
     | None -> false);
  (* Last round's untested rules. *)
  check "`{}` as a type is unit" (type_of (node (Type_record [])) = Some "unit");
  check "a record type with fields is a record" (type_of (node (Type_record [ { field_name = "a"; field_type = u8 } ])) = Some "{ a : int }");
  let try_annotated union =
    { module_name = "M"; type_declarations = []; expects = 0; imports = [];
      definitions = [ { definition_span = None; definition_name = "f"; definition_value = variable "x";
                        annotation = Some (node (Type_function { parameters = [ u8 ]; result = node (Type_apply { constructor = "Try"; arguments = [ u8; union ] }) })) } ] }
  in
  let _, added, _ = Anonymous_types.name_types plain_names (try_annotated (node (Type_tag_union (tags_of_names [ "Bad"; "Worse" ])))) in
  check "a Try's anonymous error union is `<function>_error`" (List.map (fun d -> d.type_name) added = [ "f_error" ]);
  let _, added, _ = Anonymous_types.name_types plain_names (try_annotated (node (Type_name "M.Fault"))) in
  check "a Try's named error is no new type" (added = []);
  (* One name a union shape within a module (KavaCostSize's parse and atom_of). *)
  let twice union other =
    let m = try_annotated union in
    let g = { (List.hd m.definitions) with definition_name = "g"; annotation = Some (node (Type_function { parameters = [ u8 ]; result = node (Type_apply { constructor = "Try"; arguments = [ u8; other ] }) })) } in
    let _, added, _ = Anonymous_types.name_types plain_names { m with definitions = m.definitions @ [ g ] } in
    List.map (fun d -> d.type_name) added
  in
  check "two functions' errors of one shape share the first's name"
    (twice (node (Type_tag_union (tags_of_names [ "NotASum" ]))) (node (Type_tag_union (tags_of_names [ "NotASum" ]))) = [ "f_error" ]);
  check "near miss: two shapes get two names"
    (twice (node (Type_tag_union (tags_of_names [ "NotASum" ]))) (node (Type_tag_union (tags_of_names [ "NotAWord" ]))) = [ "f_error"; "g_error" ]);
  let level_environment =
    { (environment ~types:[ (30, "M.Level") ] ()) with
      equality_declared =
        Equality.declared_types
          [ module_with "M" [ { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = "Level"; type_parameters = [];
                                definition = node (Type_apply { constructor = "List"; arguments = [ u8 ] }) } ] ] }
  in
  let level_call = node (Method_call { receiver = node ~line:30 (Variable { qualifier = None; base = "level" }); method_name = "len"; arguments = [] }) in
  check "a list alias's method is the list's" (Translate.expression level_environment level_call = Some "(Rlist.len (level))");
  check "a non-list alias's method is refused"
    (let e = { (environment ~types:[ (30, "M.Other") ] ()) with equality_declared = [] } in
     ignore (Translate.expression e level_call);
     kinds e = [ Refusal.Method_on_type (Checked_type.Named "M.Other") ]);
  let nested_operand =
    text_of_definition
      (try_fn2
         (node (Block [ node (Let { pattern = node (Binding "y");
                                    bound = node (Try_or_return (node (Match { scrutinee = variable "v"; branches = [ { pattern = node Wildcard; guard = None; body =
                                      node (Block [ node (Let { pattern = node (Binding "p"); bound = node (Try_or_return (variable "x")) }); node (Expression_statement (ok_of (variable "p"))) ]) } ] }))) });
                        node (Expression_statement (ok_of (variable "y"))) ])))
  in
  check "a `?` whose operand has its own `?`s: both are let*s" (contains_text nested_operand "let* tried_1" && contains_text nested_operand "let* tried_2" && not (contains_text nested_operand "Early_return"));
  let local_module =
    { module_name = "M"; type_declarations = []; expects = 0; imports = [];
      definitions = [ { definition_span = None; definition_name = "f"; annotation = None;
                        definition_value = node ~line:40 (Record { base = None; fields = [ { label = "count"; value = variable "c" }; { label = "name"; value = variable "n" } ] }) } ] }
  in
  let local_index = Checked_types.index [ { Checked_types.category = Checked_types.Expression; tag = "e_record";
                                            span = Some { Span.start = { line = 40; column = 1 }; stop = { line = 40; column = 2 } };
                                            type_text = "{ count: U64, name: Str }" } ] in
  let named_locals known = Local_records.name_types plain_names ~types:local_index ~declared:[] ~known_shapes:known ~pairs:[] local_module in
  check "a local record of an undeclared shape is a named type" (List.map (fun d -> d.type_name) (named_locals []) = [ "f_count_name" ]);
  check "a local record of a declared shape is not" (named_locals [ [ "count"; "name" ] ] = []);
  (* A record in `Ok(...)`: a Try's payload is a local record (the library's
     result), known by the call's checked type; a module's own `Ok` tag's
     payload is that tag's inline record, named nothing here. *)
  let ok_wrapped call_type =
    let record = node ~line:40 (Record { base = None; fields = [ { label = "count"; value = variable "c" }; { label = "name"; value = variable "n" } ] }) in
    let m = { local_module with definitions = [ { definition_span = None; definition_name = "f"; annotation = None;
                                                  definition_value = node ~line:41 (Call { callee = node (Tag "Ok"); arguments = [ record ] }) } ] } in
    let index = Checked_types.index
        [ { Checked_types.category = Checked_types.Expression; tag = "e_record"; span = Some { Span.start = { line = 40; column = 1 }; stop = { line = 40; column = 2 } }; type_text = "{ count: U64, name: Str }" };
          { Checked_types.category = Checked_types.Expression; tag = "e_call"; span = Some { Span.start = { line = 41; column = 1 }; stop = { line = 41; column = 2 } }; type_text = call_type } ] in
    List.map (fun d -> d.type_name) (Local_records.name_types plain_names ~types:index ~declared:[] ~known_shapes:[] ~pairs:[] m)
  in
  check "a record a Try's Ok holds is a named local record" (ok_wrapped "[Err(Str), Ok({ count: U64, name: Str })]" = [ "f_count_name" ]);
  check "near miss: a module's own union's Ok tag holds its inline record, named nothing" (ok_wrapped "[Ok({ count: U64, name: Str }), Pending]" = []);
  (* The shape census. *)
  let record_decl name fields =
    { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = name; type_parameters = [];
      definition = node (Type_record (List.map (fun (f, t) -> { field_name = f; field_type = node (Type_name t) }) fields)) }
  in
  let census_declared =
    Equality.declared_types
      [ module_with "A" [ record_decl "Place" [ ("line", "U64"); ("column", "U64") ]; record_decl "Token" [ ("kind", "Str"); ("line", "U64"); ("column", "U64") ] ];
        module_with "B" [ record_decl "Where" [ ("line", "U64"); ("column", "U64") ]; record_decl "Span" [ ("start", "U64"); ("stop", "U64") ] ] ]
  in
  let kinds_found = List.map (fun (f : Census.finding) -> (f.kind, f.detail)) (Census.findings census_declared []) in
  check "the census finds a duplicate shape" (List.mem ("duplicate-shape", "A.Place and B.Where: the same record") kinds_found);
  check "the census finds the same types under other names" (List.exists (fun (k, d) -> k = "same-types-other-names" && contains_text d "B.Span") kinds_found);
  check "the census finds loose fields" (List.mem ("loose-fields", "A.Token holds A.Place's fields (column, line) flat") kinds_found);
  check "a record of other types is no duplicate" (not (List.exists (fun (k, d) -> k = "duplicate-shape" && contains_text d "Span") kinds_found));
  (* Milestone 6's rules. *)
  let dict key = node (Type_apply { constructor = "Dict"; arguments = [ key; u8 ] }) in
  check "Dict(Str, U8) is (Rstr.t, int) Rdict.t" (type_of (dict (node (Type_name "Str"))) = Some "(Rstr.t, int) Rdict.t");
  check "a Dict keyed by a whole number is an Rdict" (type_of (dict u8) = Some "(int, int) Rdict.t");
  let keyed_by key =
    let e = { (environment ()) with equality_declared = census_declared @ Equality.declared_types [ module_with "A" [ record_decl "Ratio" [ ("value", "F64") ] ] ] } in
    let text = Translate.type_text e (dict key) in
    (text, kinds e)
  in
  check "a Dict keyed by a declared record of whole numbers is an Rdict"
    (keyed_by (node (Type_name "A.Place")) = (Some "(A.place, int) Rdict.t", []));
  check "near miss: one keyed by a record holding an F64 is refused"
    (snd (keyed_by (node (Type_name "A.Ratio"))) = [ Refusal.Unknown_type "Dict" ]);
  check "near miss: one keyed by an F64 is refused"
    (let e = environment () in
     ignore (Translate.type_text e (dict (node (Type_name "F64"))));
     kinds e = [ Refusal.Unknown_type "Dict" ]);
  check "a written List(Dict(Str, U64)) reads as the checker would print it"
    (Translate.checked_of_written ~module_name:"M" (node (Type_apply { constructor = "List"; arguments = [ node (Type_apply { constructor = "Dict"; arguments = [ node (Type_name "Str"); node (Type_name "U64") ] }) ] }))
    = Some (Checked_type.Applied { constructor = "List"; arguments = [ Checked_type.Applied { constructor = "Dict"; arguments = [ Checked_type.Named "Str"; Checked_type.Named "U64" ] } ] }));
  let called_lambda used_at =
    node
      (Block
         [ node (Let { pattern = node (Binding "each"); bound = node (Lambda { parameters = [ node (Binding "xs") ]; body = variable "xs" }) });
           node (Expression_statement (node (Call { callee = variable "each"; arguments = [ node ~line:50 (Variable { qualifier = None; base = "list" }) ] })));
           node (Expression_statement (node (Call { callee = variable "each"; arguments = [ node ~line:used_at (Variable { qualifier = None; base = "other" }) ] }))) ])
  in
  let typed_lambda line = Translate.lambda_parameter_types (environment ~types:[ (50, "List(Str)"); (51, "List(U8)") ] ()) (called_lambda line) in
  check "a lambda bound to a name is not lambda_parameter_types' (generalized_lambdas.ml types it)" (typed_lambda 50 = []);
  (* The review of milestone 6. *)
  check "Set(Str) is Rstr.t Rset.t" (type_of (node (Type_apply { constructor = "Set"; arguments = [ node (Type_name "Str") ] })) = Some "Rstr.t Rset.t");
  check "Set(U64) is int Rset.t" (type_of (node (Type_apply { constructor = "Set"; arguments = [ node (Type_name "U64") ] })) = Some "int Rset.t");
  check "near miss: a Set of records has no library type" (type_of (node (Type_apply { constructor = "Set"; arguments = [ node (Type_record [ { field_name = "a"; field_type = u8 } ]) ] })) = None);
  check "Set of another type (F64, whose nan compare can't tell apart as Roc does) is refused"
    (let e = environment () in
     ignore (Translate.type_text e (node (Type_apply { constructor = "Set"; arguments = [ node (Type_name "F64") ] })));
     kinds e = [ Refusal.Unknown_type "Set" ]);
  (* An inline lambda passed to a list's method takes the list's item type,
     when its parameter's name is bound once in the function. *)
  let inline_body ?(extra = []) () =
    node
      (Block
         (node (Expression_statement
                  (node (Method_call { receiver = node ~line:60 (Variable { qualifier = None; base = "bytes" }); method_name = "any";
                                       arguments = [ node (Lambda { parameters = [ node (Binding "n") ]; body = variable "n" }) ] })))
          :: extra))
  in
  let types_of body = Translate.lambda_parameter_types (environment ~types:[ (60, "List(U8)") ] ()) body in
  check "an inline lambda passed to a list's method takes its item type" (types_of (inline_body ()) = [ ("n", Checked_type.Named "U8") ]);
  check "near miss: a parameter name bound twice in the function types nothing"
    (types_of (inline_body ~extra:[ node (Let { pattern = node (Binding "n"); bound = variable "z" }) ] ()) = []);
  (* One converter: a lowercase name is a type variable, never a module's type. *)
  check "a type variable stays one" (Equality.qualify ~module_name:"M" "a" = "a");
  check "a module's own type is qualified" (Equality.qualify ~module_name:"M" "Where" = "M.Where");
  (* Naming sees only the modules a module imports. *)
  let exporter = { (module_with "Later" [ union_decl "Mode" [ "On"; "Off" ] ]) with imports = [] } in
  let annotated_importing imports = { annotated with imports; module_name = "Early" } in
  let declared_from m = Equality.declared_types [ m ] in
  let visible = Equality.visible_to in
  let owners imports =
    let m = annotated_importing imports in
    let _, added, _ = Anonymous_types.name_types ~declared:(visible m (declared_from exporter)) plain_names m in
    added
  in
  check "a module that imports the owner reuses its union" (owners [ "Later" ] = []);
  check "a module that doesn't import it names its own" (List.length (owners []) = 1);
  (* String builders (string_builders.ml): the accepted shape beside each near miss. *)
  let str_type = node (Type_name "Str") in
  let lines_fields = [ { field_name = "out"; field_type = str_type }; { field_name = "count"; field_type = u8 } ] in
  let declared_record ?(module_name = "M") name fields =
    { Equality.qualified = module_name ^ "." ^ name; module_name;
      declaration = { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = name; type_parameters = []; definition = node (Type_record fields) } }
  in
  let lines_type = declared_record "Lines" lines_fields in
  let concat a b = node (Call { callee = node (Variable { qualifier = Some "Str"; base = "concat" }); arguments = [ a; b ] }) in
  let call f arguments = node (Call { callee = variable f; arguments }) in
  let defined ?annotation name parameters body =
    ("M", { definition_span = None; definition_name = name; annotation; definition_value = node (Lambda { parameters; body }) })
  in
  let out_of r = node (Field_access { record = r; field = "out" }) in
  let destructured = node (Record_pattern [ ("out", node (Binding "out")); ("count", node (Binding "count")) ]) in
  let lines_of out count = node (Record { base = None; fields = [ { label = "out"; value = out }; { label = "count"; value = count } ] }) in
  (* `add = |{ out, count }, line| { out: <out>, count: <count> }` *)
  let add ?(count = variable "count") out = defined "add" [ destructured; node (Binding "line") ] (lines_of out count) in
  let appended = add (concat (variable "out") (variable "line")) in
  let start = defined "start" [] (lines_of (node (String_literal [ Text "kava-tree 1\\n" ])) (node (Integer "0"))) in
  let finish = defined "finish" [ node (Binding "lines") ] (out_of (variable "lines")) in
  let decide ?(declared = [ lines_type ]) ?(compared = []) ?(cut_over = []) ?(pairs = []) definitions =
    String_builders.decide ~declared ~definitions ~cut_over ~shapes:Cut_over_shapes.empty ~pairs ~compared
  in
  let role ?declared ?compared ?cut_over ?pairs definitions =
    String_builders.role (decide ?declared ?compared ?cut_over ?pairs definitions) ~roc_type:"M.Lines" ~field:"out"
  in
  let declined_for needle = function String_builders.Declined why -> contains_text why needle | _ -> false in
  let declined = declined_for "" in
  check "an accumulator only appended to and read at the end is a builder" (role [ start; appended; finish ] = String_builders.Builder);
  check "an interpolation that starts with it is an append"
    (role [ start; add (node (String_literal [ Interpolation (variable "out"); Interpolation (variable "line"); Text "\\n" ])); finish ] = String_builders.Builder);
  check "the method form own.concat(s) is an append"
    (role [ start; add (node (Method_call { receiver = variable "out"; method_name = "concat"; arguments = [ variable "line" ] })); finish ] = String_builders.Builder);
  check "a Str field nothing appends to is no candidate" (role [ start; finish ] = String_builders.Plain);
  check "prepended to: declined" (declined_for "prepends" (role [ start; add (concat (variable "line") (variable "out")); finish ]));
  check "an interpolation with it after other text: declined"
    (declined_for "prepends" (role [ start; add (node (String_literal [ Interpolation (variable "line"); Interpolation (variable "out") ])); finish ]));
  let mid_read =
    defined "add_and_read" [ node (Binding "lines"); node (Binding "line") ]
      (lines_of (concat (out_of (variable "lines")) (variable "line"))
         (node (Call { callee = node (Variable { qualifier = Some "Str"; base = "count_utf8_bytes" }); arguments = [ out_of (variable "lines") ] })))
  in
  check "read mid-build (in a definition that appends): declined" (declined_for "mid-build" (role [ start; mid_read; finish ]));
  check "the same append through a field read, read only elsewhere: a builder"
    (role [ start; defined "add_field" [ node (Binding "lines"); node (Binding "line") ] (lines_of (concat (out_of (variable "lines")) (variable "line")) (node (Integer "0"))); finish ]
    = String_builders.Builder);
  check "a record update appending to it: a builder"
    (role
       [ start;
         defined "add_update" [ node (Binding "lines"); node (Binding "line") ]
           (node (Record { base = Some (variable "lines"); fields = [ { label = "out"; value = concat (out_of (variable "lines")) (variable "line") } ] }));
         finish ]
    = String_builders.Builder);
  check "a renaming pattern { out: o } appended through o: a builder"
    (role
       [ start;
         defined "add_renamed" [ node (Record_pattern [ ("out", node (Binding "o")); ("count", node (Binding "count")) ]); node (Binding "line") ]
           (lines_of (concat (variable "o") (variable "line")) (variable "count"));
         finish ]
    = String_builders.Builder);
  check "a literal pattern { out: \"\" }: declined"
    (declined_for "matches it against a pattern"
       (role [ start; appended; defined "is_empty" [ node (Record_pattern [ ("out", node (String_pattern "")) ]) ] (node (Tag "True")); finish ]));
  check "its bound value escapes (passed on): declined"
    (declined_for "other than as an append's base" (role [ start; add ~count:(call "f" [ variable "out" ]) (concat (variable "out") (variable "line")); finish ]));
  (* Final reads, by the call graph. *)
  let size = defined "size" [ node (Binding "lines") ] (node (Call { callee = node (Variable { qualifier = Some "Str"; base = "count_utf8_bytes" }); arguments = [ out_of (variable "lines") ] })) in
  let add_sized = defined "add_sized" [ node (Binding "lines"); node (Binding "line") ] (node (Block [ node (Let { pattern = node (Binding "l"); bound = call "add" [ variable "lines"; variable "line" ] }); node (Expression_statement (call "size" [ variable "l" ])); node (Expression_statement (variable "l")) ])) in
  let builds_twice = defined "builds_twice" [ node (Binding "x") ] (call "add_sized" [ call "add_sized" [ call "start" []; variable "x" ]; variable "x" ]) in
  check "a size read after each append (the build calls the reader): declined"
    (declined_for "while it is built" (role [ start; appended; size; add_sized; builds_twice ]));
  check "the build's root reading once, after it: a builder"
    (role [ start; appended; finish; defined "shown" [ node (Binding "x") ] (call "finish" [ call "add" [ call "start" []; variable "x" ] ]) ] = String_builders.Builder);
  let in_loop =
    defined "logged" [ node (Binding "items") ]
      (node
         (Block
            [ node (Var { variable = "$l"; initial = call "start" [] });
              node (For { item = node (Binding "i"); items = variable "items";
                          body = node (Block [ node (Assign { variable = "$l"; assigned = call "add" [ variable "$l"; variable "i" ] }); node (Expression_statement (call "finish" [ variable "$l" ])) ]) });
              node (Expression_statement (call "finish" [ variable "$l" ])) ]))
  in
  check "a reader called in the build's loop: declined" (declined_for "while it is built" (role [ start; appended; finish; in_loop ]));
  (* Types: compared, shared, kept in their Roc shape. *)
  check "a type the run compares: declined" (declined_for "compares" (role ~compared:[ "M.Lines" ] [ start; appended; finish ]));
  let holder = declared_record "Holder" [ { field_name = "inner"; field_type = node (Type_name "M.Lines") } ] in
  let compared =
    match Equality.closure plain_names [ lines_type; holder ] [ "M.Holder" ] with Ok needed -> needed | Error _ -> []
  in
  check "a type compared only through another's field: declined" (declined_for "compares" (role ~declared:[ lines_type; holder ] ~compared [ start; appended; finish ]));
  check "a field name another declared record shares: declined"
    (declined_for "shared with M.Other" (role ~declared:[ lines_type; declared_record "Other" [ { field_name = "out"; field_type = str_type } ] ] [ start; appended; finish ]));
  check "a field name an anonymous record in an annotation shares: declined"
    (declined_for "shared with a record shape"
       (role
          [ start; appended; finish;
            defined ~annotation:(node (Type_function { parameters = [ node (Type_record [ { field_name = "out"; field_type = str_type } ]) ]; result = str_type })) "peek" [ node (Binding "r") ] (out_of (variable "r")) ]));
  check "a pair (port/pairs.txt): declined" (declined_for "is a pair" (role ~pairs:[ [ "count"; "out" ] ] [ start; appended; finish ]));
  check "a cut-over module's type: declined" (declined_for "cut-over module" (role ~cut_over:[ "M" ] [ start; appended; finish ]));
  ignore declined;
  let declaration_text builders =
    let environment = { (environment ()) with builders } in
    Option.value ~default:"" (Translate.type_declaration environment lines_type.declaration)
  in
  check "a builder's field is declared an Rbuilder" (contains_text (declaration_text (decide [ start; appended; finish ])) "out : Rbuilder.t");
  check "a declined field stays a Str, with its marker"
    (let t = declaration_text (decide [ start; add (concat (variable "line") (variable "out")) ]) in
     contains_text t "string-builder-declined: M.add prepends to it" && contains_text t "out : Rstr.t");
  (* A named type of a cut-over module must still be declared there. *)
  let ocaml = "type plain = A\n\nand switch_case_condition =\nMatches of int | Otherwise\n\ntype 'a parsed = { value : 'a }\ntype (_, _) pair_of = P\n" in
  check "a declared type is found" (Cut_over_shapes.declares_type ocaml "switch_case_condition");
  check "a parameterized type is found" (Cut_over_shapes.declares_type ocaml "parsed");
  check "a type renamed by hand is refused" (not (Cut_over_shapes.declares_type ocaml "case_test"));
  check "a prefix of a declared name is no declaration" (not (Cut_over_shapes.declares_type ocaml "switch_case"));
  (* Which named types generated code can name: those the roots name, and
     what their declarations name in turn; never a type only a cut-over
     function's body names (Parser.assigning_error, reached through
     Parser.program_of). *)
  let declarations =
    [ ("Ast.Program", ("Ast", node (Type_name "Block")));
      ("Ast.Block", ("Ast", node (Type_record [ { field_name = "at"; field_type = node (Type_name "Lexer.TokenPlace") } ])));
      ("Parser.assigning_error", ("Parser", node (Type_tag_union [ { tag_name = "NotAssignment"; payload_types = [] } ]))) ]
  in
  let nameable =
    Cut_over_shapes.nameable_types ~declaration_of:(fun q -> List.assoc_opt q declarations)
      [ ("K", node (Type_function { parameters = [ node (Type_name "Str") ]; result = node (Type_apply { constructor = "Try"; arguments = [ node (Type_name "Ast.Program"); node (Type_name "Lexer.Fault") ] }) })) ]
  in
  check "a type a root names is nameable" (List.mem "Ast.Program" nameable && List.mem "Lexer.Fault" nameable);
  check "one its declaration names, through an unqualified own name, is too" (List.mem "Ast.Block" nameable && List.mem "Lexer.TokenPlace" nameable);
  check "near miss: a type only a cut-over function's body names is not" (not (List.mem "Parser.assigning_error" nameable));
  check "a builtin is no module's type" (not (List.mem "Str" nameable) && not (List.mem "K.Str" nameable));
  (* A merged union's owner is seen wherever the merged one was imported. *)
  let declared_union module_name type_name =
    { Equality.qualified = module_name ^ "." ^ type_name; module_name;
      declaration = { type_declaration_span = None; named_for = None; type_kind = Alias; type_name; type_parameters = [];
                      definition = node (Type_tag_union [ { tag_name = "Shared"; payload_types = [] } ]) } }
  in
  let owner = declared_union "C" "parameter_hold" in
  let importing imports = { module_name = "S"; type_declarations = []; definitions = []; expects = 0; imports } in
  let merges = [ { Duplicate_unions.merged = "T.Hold"; owner = "C.parameter_hold" } ] in
  check "a merged union's owner is visible to a module importing the merged one's module"
    (List.memq owner (Duplicate_unions.visible_with_owners merges (importing [ "T" ]) [ owner ]));
  check "near miss: not to one that doesn't" (not (List.memq owner (Duplicate_unions.visible_with_owners merges (importing [ "U" ]) [ owner ])));
  let cut_over = [ "Ast"; "Parser" ] in
  check "a cut-over union no generated code can name is no candidate" (not (Cut_over_shapes.is_nameable ~cut_over ~nameable "Parser" "Parser.assigning_error"));
  check "near miss: a nameable cut-over type is one" (Cut_over_shapes.is_nameable ~cut_over ~nameable "Ast" "Ast.Block");
  check "and any type of a translated module is one" (Cut_over_shapes.is_nameable ~cut_over ~nameable "K" "K.Unnamed");
  (* Totality (totality.ml): which functions never raise, each case beside
     its near miss. *)
  let call ?(qualifier = Some "M") name arguments = node (Call { callee = node (Variable { qualifier; base = name }); arguments }) in
  let tagged arguments = node (Call { callee = node (Tag "Leaf"); arguments }) in
  let plus = node (Binary { operator = Plus; left = variable "x"; right = variable "x" }) in
  let defined name body = function_definition name "x" body in
  let total_of ?(cut_over = []) ?(fragments = []) definitions =
    (Totality.decide ~cut_over ~fragments ~definitions ~typed:(fun _ -> { Totality.untyped with method_builtin = (fun (e : expression) -> match e.shape with Method_call { method_name; _ } -> Some ("List." ^ method_name) | _ -> None) })).total |> List.map snd |> List.sort compare
  in
  check "a function that builds a tag is total" (total_of [ ("M", defined "f" (tagged [ variable "x" ])) ] = [ "f" ]);
  check "one with a checked `+` is not" (total_of [ ("M", defined "f" (tagged [ plus ])) ] = []);
  check "a function calling only itself is total" (total_of [ ("M", defined "f" (call "f" [ variable "x" ])) ] = [ "f" ]);
  check "a caller of a crashing function: neither is total"
    (total_of [ ("M", defined "f" (call "g" [ variable "x" ])); ("M", defined "g" (node (Crash (node (String_literal [ Text "no" ]))))) ] = []);
  check "a total function's caller is total"
    (total_of [ ("M", defined "f" (call "g" [ variable "x" ])); ("M", defined "g" (variable "x")) ] = [ "f"; "g" ]);
  check "an unqualified call is a local's, even named as a total function"
    (total_of [ ("M", defined "f" (call ~qualifier:None "g" [ variable "x" ])); ("M", defined "g" (variable "x")) ] = [ "g" ]);
  check "a call of a parameter is not total" (total_of [ ("M", defined "f" (call ~qualifier:None "x" [])) ] = []);
  check "a call of a builtin off the list is not total" (total_of [ ("M", defined "f" (call ~qualifier:(Some "List") "sublist" [ variable "x" ])) ] = []);
  check "an own `?` is caught at the boundary: total"
    (total_of [ ("M", defined "f" (node (Try_or_return (call "g" [ variable "x" ])))); ("M", defined "g" (variable "x")) ] = [ "f"; "g" ]);
  check "a cut-over module's function is never total"
    (total_of ~cut_over:[ "Lexer" ] [ ("M", defined "f" (call ~qualifier:(Some "Lexer") "g" [ variable "x" ])); ("Lexer", defined "g" (variable "x")) ] = []);
  check "a lambda's crash counts against its function"
    (total_of [ ("M", defined "f" (node (Lambda { parameters = []; body = node (Crash (node (String_literal [ Text "no" ]))) }))) ] = []);
  check "a pure lambda does not" (total_of [ ("M", defined "f" (node (Lambda { parameters = []; body = variable "x" }))) ] = [ "f" ]);
  let total = Totality.decide ~typed:(fun _ -> Totality.untyped) ~fragments:[] ~cut_over:[] ~definitions:[ ("M", defined "f" (variable "x")); ("M", defined "g" plus) ] in
  check "an operand `?` may raise, though its function would not"
    (Totality.may_raise total ~typed:Totality.untyped (node (Try_or_return (call "f" [ variable "a" ]))));
  check "an operand calling a total function does not" (not (Totality.may_raise total ~typed:Totality.untyped (call "f" [ variable "a" ])));
  check "a tag of values does not raise" (not (Totality.may_raise Totality.empty ~typed:Totality.untyped (tagged [ variable "a"; variable "b" ])));
  check "a tag of a sum may" (Totality.may_raise Totality.empty ~typed:Totality.untyped (tagged [ plus ]));
  (* The cold review's cases, each beside its near miss. *)
  let value_definition name value = { definition_span = None; definition_name = name; annotation = None; definition_value = value } in
  let crash_node = node (Crash (node (String_literal [ Text "no" ]))) in
  let qualified name = node (Variable { qualifier = Some "M"; base = name }) in
  check "a top-level value naming a crashing function is not total"
    (total_of [ ("M", value_definition "alias" (qualified "crasher")); ("M", defined "crasher" crash_node) ] = []);
  check "nor is one naming a pure function; a lambda calling it is"
    (total_of [ ("M", value_definition "alias" (qualified "pure")); ("M", defined "pure" (variable "x")); ("M", defined "f" (call "pure" [ variable "x" ])) ] = [ "f"; "pure" ]);
  check "a function given a fragment is not total" (total_of ~fragments:[ ("M", "f") ] [ ("M", defined "f" (variable "x")) ] = []);
  let branching raising = node (If { condition = variable "x"; then_branch = raising; else_branch = Some (variable "x") }) in
  check "a negation in an if branch counts" (total_of [ ("M", defined "f" (branching (node (Negate (variable "x"))))) ] = []);
  check "a method call off the list in an if branch counts"
    (total_of [ ("M", defined "f" (branching (node (Method_call { receiver = variable "x"; method_name = "get"; arguments = [] })))) ] = []);
  check "a crash in a match branch counts"
    (total_of [ ("M", defined "f" (node (Match { scrutinee = variable "x"; branches = [ { pattern = node Wildcard; guard = None; body = crash_node } ] }))) ] = []);
  check "an if of plain values does not" (total_of [ ("M", defined "f" (branching (variable "x"))) ] = [ "f" ]);
  check "f and g calling each other, g calling a crashing h: none total"
    (total_of [ ("M", defined "f" (call "g" [ variable "x" ])); ("M", defined "g" (node (Tuple [ call "f" [ variable "x" ]; call "h" [ variable "x" ] ]))); ("M", defined "h" crash_node) ] = []);
  check "the same with h pure: all three total"
    (total_of [ ("M", defined "f" (call "g" [ variable "x" ])); ("M", defined "g" (node (Tuple [ call "f" [ variable "x" ]; call "h" [ variable "x" ] ]))); ("M", defined "h" (variable "x")) ] = [ "f"; "g"; "h" ]);
  let none_total = Totality.empty in
  check "a block operand with a return may raise"
    (Totality.may_raise none_total ~typed:Totality.untyped (node (Block [ node (Return (variable "x")); node (Expression_statement (variable "x")) ])));
  check "one without does not" (not (Totality.may_raise none_total ~typed:Totality.untyped (node (Block [ node (Expression_statement (variable "x")) ]))));
  check "a lambda operand does not raise, crash and all"
    (not (Totality.may_raise none_total ~typed:Totality.untyped (node (Lambda { parameters = []; body = crash_node }))));
  let assigning value = node (Block [ node (Assign { variable = "$n"; assigned = value }); node (Expression_statement (variable "$n")) ]) in
  check "two operands assigning an outer var are both bound"
    (Totality.operand_binding_flags none_total ~typed:Totality.untyped [ assigning (variable "a"); assigning (variable "b") ] = [ true; true ]);
  check "a read beside an assignment: both bound"
    (Totality.operand_binding_flags none_total ~typed:Totality.untyped [ variable "$n"; assigning (variable "a") ] = [ true; true ]);
  check "a block assigning its own var: nothing bound"
    (Totality.operand_binding_flags none_total ~typed:Totality.untyped
       [ variable "a"; node (Block [ node (Var { variable = "$m"; initial = variable "a" }); node (Assign { variable = "$m"; assigned = variable "b" }); node (Expression_statement (variable "$m")) ]) ]
     = [ false; false ]);
  let mixed = Totality.decide ~typed:(fun _ -> Totality.untyped) ~fragments:[] ~cut_over:[] ~definitions:[ ("M", defined "f" (variable "x")); ("M", defined "g" plus) ] in
  check "Pair(g(a), f(b), g(c)) binds the first and the third"
    (Totality.operand_binding_flags mixed ~typed:Totality.untyped [ call "g" [ variable "a" ]; call "f" [ variable "b" ]; call "g" [ variable "c" ] ] = [ true; false; true ]);
  let ordered_text e =
    let t = Option.value ~default:"" (Translate.expression { (environment ()) with totality = mixed } e) in
    let at needle = let n = String.length needle in let rec go i = if i + n > String.length t then -1 else if String.sub t i n = needle then i else go (i + 1) in go 0 in
    at "let evaluated_1 = " >= 0 && at "(M.g (a))" >= 0 && at "(M.g (a))" < at "(M.g (b))" && at "let evaluated_1 = " < at "let evaluated_2 = "
    || at "let evaluated_1 = " >= 0 && at "(g (a))" >= 0 && at "(g (a))" < at "(g (b))" && at "let evaluated_1 = " < at "let evaluated_2 = "
  in
  check "a list's two raising items, in source order" (ordered_text (node (List_literal [ call "g" [ variable "a" ]; call "g" [ variable "b" ] ])));
  let interpolated a b =
    Option.value ~default:""
      (Translate.expression { (environment ~types:[ (7, "Str"); (8, "Str") ] ()) with totality = mixed }
         (node (String_literal [ Interpolation (node ~line:7 a.shape); Text "-"; Interpolation (node ~line:8 b.shape) ])))
  in
  check "an interpolation's raising values are bound in source order"
    (let t = interpolated (call "g" [ variable "a" ]) (call "g" [ variable "b" ]) in
     contains_text t "let evaluated_1 = ((M.g (a))) in\nlet evaluated_2 = ((M.g (b))) in" || contains_text t "let evaluated_1 = ((g (a))) in\nlet evaluated_2 = ((g (b))) in");
  check "plain values are not" (not (contains_text (interpolated (variable "a") (variable "b")) "evaluated_"));
  let sublist_text start len =
    Option.value ~default:""
      (Translate.expression { (environment ~types:[ (9, "List(U8)") ] ()) with totality = mixed }
         (node (Method_call { receiver = node ~line:9 (Variable { qualifier = None; base = "xs" }); method_name = "sublist";
                              arguments = [ node (Record { base = None; fields = [ { label = "start"; value = start }; { label = "len"; value = len } ] }) ] })))
  in
  check "sublist's start and len, raising, bound in source order"
    (let t = sublist_text (call "g" [ variable "a" ]) (call "g" [ variable "b" ]) in
     contains_text t "let evaluated_2 = " && contains_text t "let evaluated_3 = " && contains_text t "~start:(evaluated_2) ~len:(evaluated_3)");
  check "len written first is bound first"
    (let t =
       Option.value ~default:""
         (Translate.expression { (environment ~types:[ (9, "List(U8)") ] ()) with totality = mixed }
            (node (Method_call { receiver = node ~line:9 (Variable { qualifier = None; base = "xs" }); method_name = "sublist";
                                 arguments = [ node (Record { base = None; fields = [ { label = "len"; value = call "g" [ variable "b" ] }; { label = "start"; value = call "g" [ variable "a" ] } ] }) ] })))
     in
     contains_text t "~len:(evaluated_2) ~start:(evaluated_3)"
     && (contains_text t "let evaluated_2 = (M.g (b)) in\nlet evaluated_3 = (M.g (a))" || contains_text t "let evaluated_2 = (g (b)) in\nlet evaluated_3 = (g (a))"));
  check "plain ones stay inline" (contains_text (sublist_text (variable "a") (variable "b")) "(Rlist.sublist (xs) ~start:(a) ~len:(b))");
  let tuple_equal second =
    let at line (x : expression) = node ~line x.shape in
    Option.value ~default:""
      (Translate.expression { (environment ~types:[ (11, "U8"); (12, "U8"); (13, "U8"); (14, "U8") ] ()) with totality = mixed }
         (node (Binary { operator = Equal; left = node (Tuple [ at 11 (variable "x"); at 12 second ]); right = node (Tuple [ at 13 (variable "z"); at 14 (variable "w") ]) })))
  in
  check "a tuple ==: a raising item is evaluated before any compare"
    (let t = tuple_equal (call "g" [ variable "y" ]) in
     contains_text t "let tuple_item_2 = " && contains_text t "(tuple_item_2)" && not (contains_text t "tuple_item_1"));
  check "plain items are compared in place" (let t = tuple_equal (variable "y") in t <> "" && not (contains_text t "tuple_item_"));
  let tried_beside left =
    let body = node (Tuple [ left; node (Try_or_return (call "f" [ variable "b" ])) ]) in
    let environment = { (environment ()) with totality = mixed } in
    match Translate.definition environment (function_definition "h" "x" body) with
    | Some (first, second) -> first ^ second
    | None -> "refused: " ^ String.concat ", " (List.map (fun k -> Printf.sprintf "%d" (Hashtbl.hash k)) (kinds environment))
  in
  check "a `?` beside a raising operand to its left: each `?` in place"
    (let t = tried_beside (call "g" [ variable "a" ]) in contains_text t "Early_return" && not (contains_text t "let*"));
  check "beside a plain one: hoisted into a let*" (let t = tried_beside (variable "a") in contains_text t "let* tried_1" && not (contains_text t "Early_return"));
  (* Hoisting and `var`s: what Roc evaluates before a `?` may not assign a
     var from outside it, nor mention one the `?`'s operand assigns. *)
  let definition_text body =
    let environment = { (environment ()) with totality = mixed } in
    match Translate.definition environment (function_definition "h" "x" body) with
    | Some (first, second) -> first ^ second
    | None -> "refused: " ^ String.concat ", " (List.map Refusal.kind_text (kinds environment))
  in
  let with_var_n value = node (Block [ node (Var { variable = "$n"; initial = variable "x" }); node (Expression_statement value) ]) in
  let tried e = node (Try_or_return e) in
  let in_place t = contains_text t "Early_return" && not (contains_text t "let*") in
  let hoisted_text t = contains_text t "let* tried_1" && not (contains_text t "Early_return") in
  check "an assignment to an outer var left of a `?`: each `?` in place"
    (in_place (definition_text (with_var_n (node (Tuple [ assigning (variable "y"); tried (call "f" [ variable "$n" ]) ])))));
  check "a block assigning its own var there: hoisted"
    (hoisted_text
       (definition_text
          (with_var_n
             (node
                (Tuple
                   [ node (Block [ node (Var { variable = "$m"; initial = variable "a" }); node (Assign { variable = "$m"; assigned = variable "b" }); node (Expression_statement (variable "$m")) ]);
                     tried (call "f" [ variable "$n" ]) ])))));
  check "a var read left of a `?` whose operand assigns it: each `?` in place"
    (in_place (definition_text (with_var_n (node (Tuple [ variable "$n"; tried (assigning (variable "y")) ])))));
  check "a plain value there: hoisted" (hoisted_text (definition_text (with_var_n (node (Tuple [ variable "a"; tried (assigning (variable "y")) ])))));
  check "two `?`s, an assignment left of the inner one: each `?` in place"
    (in_place (definition_text (with_var_n (tried (call "f" [ assigning (variable "y"); tried (call "f" [ variable "$n" ]) ])))));
  check "two `?`s, a plain value there: hoisted"
    (hoisted_text (definition_text (with_var_n (tried (call "f" [ variable "a"; tried (call "f" [ variable "$n" ]) ])))));
  (* A generated name never captures a Roc one: where the definition
     mentions a Roc name spelled as one, the generated one is primed. *)
  check "a Roc evaluated_1 read in an operand: the let is evaluated_1'"
    (let t = definition_text (node (Tuple [ call "g" [ variable "a" ]; call "g" [ variable "evaluated_1" ] ])) in
     contains_text t "let evaluated_1' = " && contains_text t "(M.g (evaluated_1))" && contains_text t "(evaluated_1', evaluated_2)"
     || contains_text t "let evaluated_1' = " && contains_text t "(g (evaluated_1))" && contains_text t "(evaluated_1', evaluated_2)");
  check "with no such Roc name: evaluated_1"
    (let t = definition_text (node (Tuple [ call "g" [ variable "a" ]; call "g" [ variable "b" ] ])) in
     contains_text t "let evaluated_1 = " && not (contains_text t "'"));
  check "a Roc tried_1 beside a `?`: the let* is tried_1'"
    (let t = tried_beside (variable "tried_1") in contains_text t "let* tried_1' = " && contains_text t "(tried_1, tried_1')");
  let beside_binder parameter =
    definition_text (node (Tuple [ call "g" [ variable "a" ]; call "g" [ variable "b" ]; node (Lambda { parameters = [ node (Binding parameter) ]; body = variable "x" }) ])) in
  check "a Roc binder evaluated_1, never read: the let is evaluated_1'"
    (let t = beside_binder "evaluated_1" in contains_text t "let evaluated_1' = " && not (contains_text t "let evaluated_1 = "));
  check "a binder named otherwise: evaluated_1" (let t = beside_binder "z" in contains_text t "let evaluated_1 = " && not (contains_text t "evaluated_1'"));
  check "with no such Roc name: tried_1" (let t = tried_beside (variable "a") in contains_text t "let* tried_1 = " && not (contains_text t "'"));
  let tuple_compare first =
    let at line (x : expression) = node ~line x.shape in
    let environment = { (environment ~types:[ (11, "U8"); (12, "U8"); (13, "U8"); (14, "U8") ] ()) with totality = mixed } in
    let body = node (Binary { operator = Equal; left = node (Tuple [ at 11 first; at 12 (call "g" [ variable "y" ]) ]); right = node (Tuple [ at 13 (variable "z"); at 14 (variable "w") ]) }) in
    match Translate.definition environment (function_definition "h" "x" body) with Some (first, second) -> first ^ second | None -> "refused"
  in
  check "a Roc tuple_item_2 in a tuple ==: the let is tuple_item_2'"
    (let t = tuple_compare (variable "tuple_item_2") in contains_text t "let tuple_item_2' = " && contains_text t "(tuple_item_2)" && contains_text t "(tuple_item_2')");
  check "with no such Roc name: tuple_item_2"
    (let t = tuple_compare (variable "x") in contains_text t "let tuple_item_2 = " && not (contains_text t "tuple_item_2'"));
  let parenthesized_compare second =
    let at line (x : expression) = node ~line x.shape in
    Option.value ~default:"refused"
      (Translate.expression { (environment ~types:[ (11, "U8"); (12, "U8"); (13, "U8"); (14, "U8") ] ()) with totality = mixed }
         (node (Binary { operator = Equal; left = node (Tuple [ at 11 (variable "x"); node (Parenthesized (at 12 second)) ]); right = node (Tuple [ at 13 (variable "z"); at 14 (variable "w") ]) })))
  in
  check "a parenthesized raising item: bound and compared by its type"
    (let t = parenthesized_compare (call "g" [ variable "y" ]) in contains_text t "let tuple_item_2 = " && contains_text t "U8.is_eq (tuple_item_2)");
  check "a parenthesized plain one: compared in place"
    (let t = parenthesized_compare (variable "y") in t <> "refused" && not (contains_text t "tuple_item_"));
  (* A block's own var hides only the assignments after it in that block. *)
  let declaring = node (Block [ node (Var { variable = "$n"; initial = variable "a" }); node (Expression_statement (variable "$n")) ]) in
  let one_operand = node (Tuple [ declaring; assigning (variable "b") ]) in
  check "one operand: a block declaring $n, then one assigning an outer $n: it assigns $n"
    (Totality.assigned_outside one_operand = [ "$n" ]);
  check "so beside a plain operand, both are bound"
    (Totality.operand_binding_flags none_total ~typed:Totality.untyped [ variable "a"; one_operand ] = [ true; true ]);
  check "{ $n = y; var $n = c; $n } assigns the outer $n"
    (Totality.assigned_outside
       (node (Block [ node (Assign { variable = "$n"; assigned = variable "y" }); node (Var { variable = "$n"; initial = variable "c" }); node (Expression_statement (variable "$n")) ]))
     = [ "$n" ]);
  check "{ var $n = c; $n = y; $n } does not"
    (Totality.assigned_outside
       (node (Block [ node (Var { variable = "$n"; initial = variable "c" }); node (Assign { variable = "$n"; assigned = variable "y" }); node (Expression_statement (variable "$n")) ]))
     = []);
  (* The decisions moved into totality.ml, each pinned beside its near miss. *)
  check "{ var $n = 0; { $n = 1 } } assigns no outer var"
    (Totality.assigned_outside
       (node (Block [ node (Var { variable = "$n"; initial = variable "a" }); node (Expression_statement (assigning (variable "b"))) ]))
     = []);
  check "{ { $n = 1 } } assigns the outer $n"
    (Totality.assigned_outside (node (Block [ node (Expression_statement (assigning (variable "b"))) ])) = [ "$n" ]);
  let tried_f = tried (call "f" [ variable "b" ]) in
  check "a `?` in an if's branch is not evaluated directly"
    (Totality.direct_tries (node (If { condition = variable "c"; then_branch = tried_f; else_branch = Some (variable "a") })) = []);
  check "one in its condition is"
    (List.map (fun (e : expression) -> e.id) (Totality.direct_tries (node (If { condition = tried_f; then_branch = variable "a"; else_branch = Some (variable "a") })))
     = [ tried_f.id ]);
  check "a loop's parts are no hoist scope"
    (Totality.statement_hoist_scope (node (While { condition = tried_f; body = node (Block [ node (Expression_statement (variable "a")) ]) })) = []);
  check "an expression statement's are"
    (List.map (fun (e : expression) -> e.id) (Totality.statement_hoist_scope (node (Expression_statement tried_f))) = [ tried_f.id ]);
  (* A var that shadows a var in scope is refused: Roc only warns. *)
  let var_shadowing =
    with_var_n
      (node
         (Tuple
            [ node (Block [ node (Assign { variable = "$n"; assigned = variable "y" }); node (Var { variable = "$n"; initial = variable "c" }); node (Expression_statement (variable "$n")) ]);
              tried (call "f" [ variable "$n" ]) ]))
  in
  check "var $n = x; ({ $n = y; var $n = c; $n }, M.f($n)?): refused, the var shadows a var"
    (List.mem (Refusal.Var_shadows_var "$n") (refused_definition (function_definition "h" "x" var_shadowing)));
  let sibling_vars =
    node
      (Tuple
         [ node (Block [ node (Var { variable = "$m"; initial = variable "a" }); node (Expression_statement (variable "$m")) ]);
           node (Block [ node (Var { variable = "$m"; initial = variable "b" }); node (Expression_statement (variable "$m")) ]) ])
  in
  check "two sibling blocks, each with its own $m: no shadowing"
    (not (List.mem (Refusal.Var_shadows_var "$m") (refused_definition (function_definition "h" "x" sibling_vars))));
  (* A hoisted `?` runs before an assignment Roc makes after it. *)
  check "(M.f($n)?, M.f({ $n = y; $n })?): both hoisted, the first reading $n before the assignment"
    (let t = definition_text (with_var_n (node (Tuple [ tried (call "f" [ variable "$n" ]); tried (call "f" [ assigning (variable "y") ]) ]))) in
     let at needle = let n = String.length needle in let rec go i = if i + n > String.length t then -1 else if String.sub t i n = needle then i else go (i + 1) in go 0 in
     hoisted_text t
     && (at "let* tried_1 = (M.f (!n))" >= 0 || at "let* tried_1 = (f (!n))" >= 0)
     && at "let* tried_1" < at "let* tried_2" && at "let* tried_2" < at "n := y");
  (* What Roc evaluates after a `?` stays after it: no reason not to hoist. *)
  check "a raising call of a `?`: hoisted" (hoisted_text (definition_text (call "g" [ tried (call "f" [ variable "b" ]) ])));
  check "a raising operand right of a `?`: hoisted" (hoisted_text (definition_text (node (Tuple [ tried (call "f" [ variable "b" ]); call "g" [ variable "a" ] ]))));
  check "two `?`s, a raising argument left of the inner one: each `?` in place"
    (in_place (definition_text (tried (call "f" [ call "g" [ variable "a" ]; tried (call "f" [ variable "b" ]) ]))));
  check "a tuple's two raising items, in source order" (ordered_text (node (Tuple [ call "g" [ variable "a" ]; call "g" [ variable "b" ] ])));
  (* `==` by its type's equality: a nominal type's own is_eq is a call. *)
  let equal = node (Binary { operator = Equal; left = variable "x"; right = variable "x" }) in
  let comparing equality definitions =
    (Totality.decide ~cut_over:[] ~fragments:[] ~definitions ~typed:(fun _ -> { Totality.untyped with equality = (fun _ -> equality) })).total
    |> List.map snd |> List.sort compare
  in
  let own_is_eq = Totality.Calls { qualifier = Some "M.T"; base = "is_eq" } in
  check "== by a crashing is_eq is not total" (comparing own_is_eq [ ("M", defined "f" equal); ("M", defined "T.is_eq" crash_node) ] = []);
  check "== by a pure is_eq is" (comparing own_is_eq [ ("M", defined "f" equal); ("M", defined "T.is_eq" (variable "x")) ] = [ "T.is_eq"; "f" ]);
  check "== by a primitive equality is" (comparing Totality.Primitive [ ("M", defined "f" equal) ] = [ "f" ]);
  check "== by a derived or unknown one is not" (comparing Totality.Unknown [ ("M", defined "f" equal) ] = []);
  (* The tuple's own equality is unknown and its items' primitive: total
     only if the items are looked at, not the tuple. *)
  check "a tuple == looks at each item's equality"
    ((Totality.decide ~cut_over:[] ~fragments:[]
        ~definitions:[ ("M", defined "f" (node (Binary { operator = Equal; left = node (Tuple [ variable "x" ]); right = node (Tuple [ variable "x" ]) }))) ]
        ~typed:(fun _ ->
          { Totality.untyped with equality = (fun (e : expression) -> match e.shape with Tuple _ -> Totality.Unknown | _ -> Totality.Primitive) }))
       .total
     |> List.map snd = [ "f" ]);
  check "an item of unknown equality is not total"
    (comparing Totality.Unknown [ ("M", defined "f" (node (Binary { operator = Equal; left = node (Tuple [ variable "x" ]); right = node (Tuple [ variable "x" ]) }))) ] = []);
  (* Builtins: the allow-list, a function argument's body looked into. *)
  let mapped f = node (Method_call { receiver = variable "x"; method_name = "map"; arguments = [ f ] }) in
  let lambda body = node (Lambda { parameters = [ node (Binding "y") ]; body }) in
  let crash = node (Crash (node (String_literal [ Text "no" ]))) in
  check "x.map of a pure lambda is total" (total_of [ ("M", defined "f" (mapped (lambda (variable "y")))) ] = [ "f" ]);
  check "x.map of a crashing lambda is not" (total_of [ ("M", defined "f" (mapped (lambda crash))) ] = []);
  check "x.map of a total function of the run is total"
    (total_of [ ("M", defined "f" (mapped (node (Variable { qualifier = Some "M"; base = "g" })))); ("M", defined "g" (variable "x")) ] = [ "f"; "g" ]);
  check "x.map of a parameter is not" (total_of [ ("M", defined "f" (mapped (variable "x"))) ] = []);
  check "a method the allow-list lacks is not total"
    (total_of [ ("M", defined "f" (node (Method_call { receiver = variable "x"; method_name = "get"; arguments = [ variable "x" ] }))) ] = []);
  check "List.len(x) is total" (total_of [ ("M", defined "f" (call ~qualifier:(Some "List") "len" [ variable "x" ])) ] = [ "f" ]);
  check "List.len of a sum is not" (total_of [ ("M", defined "f" (call ~qualifier:(Some "List") "len" [ plus ])) ] = []);
  check "List.get(x, 0) stays off the list" (total_of [ ("M", defined "f" (call ~qualifier:(Some "List") "get" [ variable "x"; variable "x" ])) ] = []);
  check "U64.plus stays off the list" (total_of [ ("M", defined "f" (call ~qualifier:(Some "U64") "plus" [ variable "x"; variable "x" ])) ] = []);
  check "no lookup and no number operation is on the list"
    (List.for_all
       (fun (b : Totality.builtin) ->
         let method_name = List.nth (String.split_on_char '.' b.builtin) 1 and type_name = List.hd (String.split_on_char '.' b.builtin) in
         (not (List.mem method_name [ "get"; "first"; "last"; "sublist"; "drop_first"; "split_first"; "from_utf8" ]))
         && not (List.mem type_name [ "U8"; "U32"; "U64"; "I64"; "F64" ]))
       Totality.total_builtins);
  check "every entry gives its reason" (List.for_all (fun (b : Totality.builtin) -> b.reason <> "") Totality.total_builtins);
  (* docs/builtins.md's allow-list table, and only it: each row's builtin
     and Calls column, both ways against total_builtins. *)
  let allow_list_rows doc =
    let rec section = function
      | [] -> []
      | l :: rest -> if String.starts_with ~prefix:"## Builtins that never raise" l then rest else section rest
    in
    let rec rows = function
      | [] -> []
      | l :: rest when String.starts_with ~prefix:"## " l -> ignore rest; []
      | l :: rest -> (
        match List.map String.trim (String.split_on_char '|' l) with
        | [ ""; name; calls; _; "" ] when String.length name > 2 && name.[0] = '`' ->
          (String.sub name 1 (String.length name - 2), calls) :: rows rest
        | _ -> rows rest)
    in
    List.sort compare (rows (section (String.split_on_char '\n' doc)))
  in
  let code_rows =
    List.sort compare (List.map (fun (b : Totality.builtin) -> (b.builtin, String.concat ", " (List.map string_of_int b.calls))) Totality.total_builtins)
  in
  let doc = In_channel.with_open_bin "../docs/builtins.md" In_channel.input_all in
  check "docs/builtins.md's allow-list table is total_builtins, Calls and all" (allow_list_rows doc = code_rows);
  (* `open Roc` only where a module names the library (emit.ml). *)
  let lib_modules =
    List.sort compare
      (List.filter_map
         (fun f -> if Filename.check_suffix f ".ml" then Some (String.capitalize_ascii (Filename.chop_suffix f ".ml")) else None)
         (Array.to_list (Sys.readdir "../roc_builtins")))
  in
  check "Emit.library_modules is roc_builtins/'s modules" (List.sort compare Emit.library_modules = lib_modules);
  check "a text naming Rlist. names the library" (Emit.names_library "let x = Rlist.len xs");
  check "a type of Rstr names the library" (Emit.names_library "type t = { s : Rstr.t }");
  check "near miss: Lexer's fields name no library module" (not (Emit.names_library "type spanned = { kind : Lexer.token_kind; line : int }"));
  check "near miss: a longer name ending in Rlist is no library module" (not (Emit.names_library "let x = Kava_rlist.len xs"));
  check "near miss: Rlist inside a path is another module's" (not (Emit.names_library "let x = Other.Rlist.len xs"));
  check "a row the code lacks breaks it"
    (allow_list_rows (doc ^ "| `List.get` | | a result |\n") <> code_rows);
  check "a row elsewhere in the doc does not count"
    (allow_list_rows ("## List\n| `List.get` | | x |\n" ^ doc) = code_rows);
  check "a Calls column that differs breaks it"
    (let needle = "| `List.map` | 1 |" in
     let n = String.length needle in
     let rec at i = if String.sub doc i n = needle then i else at (i + 1) in
     let i = at 0 in
     allow_list_rows (String.sub doc 0 i ^ "| `List.map` | |" ^ String.sub doc (i + n) (String.length doc - i - n)) <> code_rows);
  let two_calls name = node (Call { callee = node (Tag "Pair"); arguments = [ call name [ variable "a" ]; call name [ variable "b" ] ] }) in
  let text_with e = Option.value ~default:"" (Translate.expression { (environment ()) with totality = total } e) in
  check "two calls of a total function need no evaluated_N lets" (not (contains_text (text_with (two_calls "f")) "evaluated_"));
  check "two calls of a raising one keep them" (contains_text (text_with (two_calls "g")) "let evaluated_1 = ");
  (* Named arguments (named_arguments.ml), each case beside its near miss. *)
  let record_parameter fields = node (Record_pattern (List.map (fun f -> (f, node (Binding f))) fields)) in
  let taking name fields body =
    { definition_span = None; definition_name = name; annotation = Some (node (Type_function { parameters = [ u8 ]; result = u8 }));
      definition_value = node (Lambda { parameters = [ record_parameter fields ]; body }) }
  in
  let literal fields = node (Record { base = None; fields = List.map (fun f -> { label = f; value = variable "v" }) fields }) in
  let caller argument = { (value_definition "caller" (call "f" [ argument ])) with definition_value = node (Lambda { parameters = []; body = call "f" [ argument ] }) } in
  let converted ?(entries = []) ?(cut_over = []) ?(pairs = []) definitions =
    (Named_arguments.decide ~definitions ~entries ~cut_over ~pairs).converted
  in
  let f_ab = ("M", taking "f" [ "a"; "b" ] (variable "a")) in
  check "a record parameter every caller fills with a literal is labelled" (converted [ f_ab; ("M", caller (literal [ "b"; "a" ])) ] = [ (("M", "f"), 0) ]);
  check "not when a caller passes a record value" (converted [ f_ab; ("M", caller (variable "r")) ] = []);
  check "not when a caller's literal lacks a field" (converted [ f_ab; ("M", caller (literal [ "a" ])) ] = []);
  check "not when the function is read as a value"
    (converted [ f_ab; ("M", caller (literal [ "a"; "b" ])); ("M", value_definition "g" (qualified "f")) ] = []);
  check "not for an entry point" (converted ~entries:[ ("M", "f") ] [ f_ab; ("M", caller (literal [ "a"; "b" ])) ] = []);
  check "not in a cut-over module" (converted ~cut_over:[ "M" ] [ f_ab; ("M", caller (literal [ "a"; "b" ])) ] = []);
  check "not for a pair's fields" (converted ~pairs:[ [ "b"; "a" ] ] [ f_ab; ("M", caller (literal [ "a"; "b" ])) ] = []);
  check "not when never called" (converted [ f_ab ] = []);
  let nested = ("M", { (taking "f" [ "a" ] (variable "a")) with definition_value = node (Lambda { parameters = [ node (Record_pattern [ ("a", node (Tuple_pattern [])) ]) ]; body = variable "a" }) }) in
  check "not an empty record (`|{}|`, called with `{}`)" (converted [ ("M", taking "f" [] (variable "x")); ("M", caller (literal [])) ] = []);
  check "a one-field record is" (converted [ ("M", taking "f" [ "a" ] (variable "a")); ("M", caller (literal [ "a" ])) ] = [ (("M", "f"), 0) ]);
  check "not when a field's pattern is more than a name" (converted [ nested; ("M", caller (literal [ "a" ])) ] = []);
  let labelled_env = { (environment ()) with named_arguments = { Named_arguments.converted = [ (("M", "f"), 0) ] } } in
  check "the call passes labels"
    (contains_text (Option.value ~default:"" (Translate.expression labelled_env (call "f" [ literal [ "a"; "b" ] ]))) "~a:(v) ~b:(v)");
  check "the definition takes them"
    (match Translate.definition labelled_env (taking "f" [ "a"; "b" ] (variable "a")) with Some (first, second) -> contains_text (first ^ second) "~a:(a) ~b:(b)" | None -> false);
  check "a function not converted keeps its record"
    (not (contains_text (Option.value ~default:"" (Translate.expression (environment ()) (call "f" [ literal [ "a"; "b" ] ]))) "~a:"));
  (* One rule for OCaml names (translate.ml, `name_resolution`): every read
     reaches in OCaml the binding it reaches in Roc. Each shape refused,
     beside a near miss; a refused definition gives no text. *)
  let named_call f arguments = node (Call { callee = variable f; arguments }) in
  let own_read n = node (Variable { qualifier = Some "M"; base = n }) in
  let set v e = node (Assign { variable = v; assigned = e }) in
  let var v e = node (Var { variable = v; initial = e }) in
  let value e = node (Expression_statement e) in
  let bind n e = node (Let { pattern = node (Binding n); bound = e }) in
  (* Assigned inside an `if`, so the var stays a `ref`. *)
  let set_in_if statements = value (node (If { condition = variable "c"; then_branch = node (Block (statements @ [ value (variable "x") ])); else_branch = Some (variable "x") })) in
  (* f = |x| body, with names.txt lines [renames]: its refusals, its text (none when refused). *)
  let resolved renames body =
    let environment = environment () in
    List.iter (fun (k, v) -> Hashtbl.replace environment.names.Names.renames k v) renames;
    let result = Translate.definition environment (function_definition "f" "x" body) in
    (kinds environment, Option.map (fun (first, second) -> first ^ second) result)
  in
  let translated_with needle (refusals, text) = refusals = [] && match text with Some t -> contains_text t needle | None -> false in
  (* (a) Two vars given one OCaml name. *)
  let two_shadowing b_target =
    resolved [ ("M.f:$a", "t"); ("M.f:$b", b_target) ]
      (node (Block [ var "$a" (variable "x"); var "$b" (variable "y"); set "$a" (named_call "g" [ variable "$a" ]); value (named_call "h" [ variable "$a"; variable "$b" ]) ]))
  in
  check "renamed onto two names: translated" (translated_with "(h (t) (u))" (two_shadowing "u"));
  let two_refs b_target =
    resolved [ ("M.f:$a", "t"); ("M.f:$b", b_target) ]
      (node (Block [ var "$a" (variable "x"); var "$b" (variable "x"); set_in_if [ set "$a" (named_call "g" [ variable "$a" ]); set "$b" (named_call "g" [ variable "$b" ]) ]; value (named_call "h" [ variable "$a"; variable "$b" ]) ]))
  in
  check "two ref vars renamed apart: translated" (translated_with "t := " (two_refs "u"));
  let renamed_onto_var a_target =
    resolved [ ("M.f:$a", a_target) ]
      (node (Block [ var "$a" (variable "x"); var "$b" (variable "y"); set "$b" (named_call "g" [ variable "$b" ]); value (named_call "h" [ variable "$a"; variable "$b" ]) ]))
  in
  check "$a renamed onto c beside var $b: translated" (translated_with "(h (c) (b))" (renamed_onto_var "c"));
  (* (b) A var beside the module's own name read qualified. *)
  let limit_read later =
    resolved [] (node (Block ([ var "$limit" (own_read "limit"); set "$limit" (named_call "g" [ variable "$limit" ]) ] @ later)))
  in
  check "M.limit read in $limit's initializer only: translated" (translated_with "let limit = (limit) in" (limit_read [ value (named_call "h" [ variable "$limit" ]) ]));
  (* (c) Both sides compared as OCaml spells them. *)
  let beside_type a_target =
    resolved [ ("M.f:$a", a_target) ]
      (node (Block [ bind "type" (variable "x"); var "$a" (variable "y"); set "$a" (named_call "g" [ variable "$a" ]); value (named_call "h" [ variable "type"; variable "$a" ]) ]))
  in
  check "$a renamed onto kind beside a plain type: translated, type is type_" (translated_with "(h (type_) (kind))" (beside_type "kind"));
  let bare_rename plain =
    resolved [ ("count", "n") ]
      (node (Block [ bind plain (variable "x"); var "$count" (variable "y"); set "$count" (named_call "g" [ variable "$count" ]); value (named_call "h" [ variable plain; variable "$count" ]) ]))
  in
  check "beside a plain m: translated" (translated_with "(h (m) (n))" (bare_rename "m"));
  check "$a renamed onto count, where a plain count is OCaml total: translated"
    (translated_with "(h (total) (count))"
       (resolved [ ("M.f:$a", "count"); ("count", "total") ]
          (node (Block [ bind "count" (variable "x"); var "$a" (variable "y"); set "$a" (named_call "g" [ variable "$a" ]); value (named_call "h" [ variable "count"; variable "$a" ]) ]))));
  (* (d) A ref var beside the module's function it calls. *)
  let calls_count variable_name =
    resolved [] (node (Block [ var variable_name (variable "x"); set_in_if [ set variable_name (named_call "g" [ variable variable_name ]) ]; value (node (Call { callee = own_read "count"; arguments = [ variable variable_name ] })) ]))
  in
  check "a ref $total, then M.count called: translated" (translated_with "(count (!total))" (calls_count "$total"));
  (* Generated names avoid a var's new name. *)
  check "a var renamed onto loop_1, carried by a loop: the local function is loop_1'"
    (let renames = [ ("M.f:$y", "loop_1") ] in
     let body = node (Block [ var "$y" (variable "x"); node (While { condition = variable "c"; body = node (Block [ set "$y" (variable "z") ]) }); value (variable "$y") ]) in
     translated_with "let rec loop_1' loop_1 =" (resolved renames body));
  (* A var declared where a var of its Roc name is in scope (Var_shadows_var). *)
  check "a var shadowing a var: refused, no text"
    (let refusals, text =
       resolved [] (node (Block [ var "$a" (variable "x"); value (node (Block [ var "$a" (variable "y"); value (variable "$a") ])); value (variable "$a") ]))
     in
     text = None && refusals = [ Refusal.Var_shadows_var "$a" ]);
  (* A name spelled as a derived equality is no refusal: the names check
     holds it (transpiler/checks/name_fixtures.ml, names_local_is_eq and
     names_definition_is_eq). *)
  let binds name = resolved [] (node (Block [ bind name (variable "x"); value (variable name) ])) in
  check "a binding spelled token_is_eq: translated" (translated_with "let token_is_eq = x in" (binds "token_is_eq"));
  (* The module's own renamed function read unqualified would be spelled
     by its Roc name, not its rename. *)
  let calls_advance callee = resolved [ ("M.advance", "next_state") ] (node (Block [ value (node (Call { callee; arguments = [ variable "x" ] })) ])) in
  check "M.advance(x): translated as next_state" (translated_with "(next_state (x))" (calls_advance (own_read "advance")));
  check "a local advance read beside the rename: translated"
    (translated_with "(advance (x))"
       (resolved [ ("M.advance", "next_state") ] (node (Block [ bind "advance" (variable "g"); value (named_call "advance" [ variable "x" ]) ]))));
  (* Each binder and read the walk knows: its near miss translated (the
     captures are the names check's fixtures, transpiler/checks/name_fixtures.ml). *)
  let calls_where_is_eq local =
    resolved [ ("M.Where.is_eq", "where_equal") ]
      (node (Block [ bind local (variable "x"); value (node (Call { callee = node (Variable { qualifier = Some "M.Where"; base = "is_eq" }); arguments = [ variable "a"; variable "b" ] })) ]))
  in
  check "under a local other: translated" (translated_with "(where_equal (a) (b))" (calls_where_is_eq "other"));
  let assigned_only name =
    resolved [] (node (Block [ var "$y" (variable "x"); bind name (variable "x"); set "$y" (variable "z"); value (named_call "h" [ variable name ]) ]))
  in
  check "under a plain w: translated" (translated_with "(h (w))" (assigned_only "w"));
  let loop_reading own_name =
    resolved []
      (node
         (Block
            [ var "$y" (variable "x");
              node (While { condition = variable "c"; body = node (Block [ set "$y" (named_call "g" [ own_read own_name ]) ]) });
              value (variable "$y") ]))
  in
  check "a loop reading M.loop_1: the local function is loop_1'" (translated_with "let rec loop_1' y =" (loop_reading "loop_1"));
  check "one reading M.loop_2: loop_1" (translated_with "let rec loop_1 y =" (loop_reading "loop_2"));
  let guard_reading name =
    resolved []
      (node
         (Block
            [ var "$k" (variable "x");
              set "$k" (named_call "g" [ variable "$k" ]);
              value
                (node
                   (Match
                      { scrutinee = variable "c";
                        branches =
                          [ { pattern = node (Binding "v"); guard = Some (variable name); body = named_call "h" [ variable "v"; variable "$k" ] };
                            { pattern = node Wildcard; guard = None; body = variable "$k" } ] })) ]))
  in
  check "a guard reading j: translated" (translated_with " when j " (guard_reading "j"));
  let item_named name =
    resolved []
      (node
         (Block
            [ var "$y" (variable "x");
              node (For { item = node (Binding name); items = variable "xs"; body = node (Block [ value (named_call "h" [ variable "$y" ]) ]) });
              value (variable "$y") ]))
  in
  check "an item named item: translated" (translated_with "(h (y))" (item_named "item"));
  let branch_binding name =
    resolved []
      (node
         (Block
            [ var "$y" (variable "x");
              value
                (node
                   (Match
                      { scrutinee = variable "c";
                        branches =
                          [ { pattern = node (Tag_pattern { tag = "Ok"; payloads = [ node (Binding name) ] }); guard = None; body = named_call "h" [ variable "$y" ] };
                            { pattern = node (Tag_pattern { tag = "Err"; payloads = [ node (Binding "e") ] }); guard = None; body = variable "$y" } ] })) ]))
  in
  check "a branch binding v: translated" (translated_with "(h (y))" (branch_binding "v"));
  let parameter_named name =
    let environment = environment () in
    let result = Translate.definition environment (function_definition "f" name (node (Block [ value (own_read "limit") ]))) in
    (kinds environment, Option.map (fun (first, second) -> first ^ second) result)
  in
  check "a parameter x: translated" (translated_with "limit" (parameter_named "x"));
  (* Roc's scoping puts a local's own name in its right side (Can.zig:10048,
     10100): a lambda reading it is a local recursive function. *)
  let local_lambda body_callee =
    resolved [] (node (Block [ bind "k" (node (Lambda { parameters = [ node (Binding "n") ]; body = named_call body_callee [ variable "n" ] })); value (named_call "k" [ variable "x" ]) ]))
  in
  check "k = |n| k(n): let rec" (translated_with "let rec k = " (local_lambda "k"));
  check "k = |n| g(n): a plain let" (let _, text = local_lambda "g" in match text with Some t -> contains_text t "let k = " && not (contains_text t "let rec") | None -> false);
  (* Pass 3, options (options.ml): which unions are options, each beside a near miss. *)
  let anonymous ?(named_for = Some "a place") name tags =
    { type_declaration_span = None; named_for; type_kind = Alias; type_name = name; type_parameters = [];
      definition = node (Type_tag_union (List.map (fun (tag, payloads) -> { tag_name = tag; payload_types = payloads }) tags)) }
  in
  let step = node (Type_name "Ast.Step") in
  let options_of ?(module_name = "P") ?(cut_over = []) ?(cut_over_options = []) ?(reached = []) decls =
    let m = { module_name; type_declarations = decls; definitions = []; expects = 0; imports = [] } in
    let options = Options.decide ~cut_over_options ~compared:[] ~cut_over ~modules:[ (m, Checked_types.index [], reached) ] in
    List.map fst options.unions
  in
  let postfix = anonymous "postfix_no_step_stepped" [ ("NoStep", []); ("Stepped", [ step ]) ] in
  check "a two-tag union, one payload and one bare: an option" (options_of [ postfix ] = [ "P.postfix_no_step_stepped" ]);
  check "a cut-over module's union that port/cut_over_shapes.txt calls an option is one"
    (options_of ~cut_over:[ "P" ] ~cut_over_options:[ "P.postfix_no_step_stepped" ] [ postfix ] = [ "P.postfix_no_step_stepped" ]);
  check "near miss: one the table doesn't name stays plain" (options_of ~cut_over:[ "P" ] [ postfix ] = []);
  let roles decls =
    let m = { module_name = "P"; type_declarations = decls; definitions = []; expects = 0; imports = [] } in
    List.map (fun (_, (o : Options.option_union)) -> (o.some_tag, o.none_tag))
      (Options.decide ~cut_over_options:[] ~compared:[] ~cut_over:[] ~modules:[ (m, Checked_types.index [], []) ]).unions
  in
  check "bare tag first: the payload's tag is Some, the bare one None" (roles [ postfix ] = [ ("Stepped", "NoStep") ]);
  check "payload tag first: the same roles" (roles [ anonymous "postfix_no_step_stepped" [ ("Stepped", [ step ]); ("NoStep", []) ] ] = [ ("Stepped", "NoStep") ]);
  check "three tags: none" (options_of [ anonymous "u" [ ("A", []); ("B", [ step ]); ("C", []) ] ] = []);
  check "both with a payload: none" (options_of [ anonymous "u" [ ("A", [ step ]); ("B", [ step ]) ] ] = []);
  check "both bare: none" (options_of [ anonymous "u" [ ("A", []); ("B", []) ] ] = []);
  check "a payload of two: none" (options_of [ anonymous "u" [ ("A", []); ("B", [ step; step ]) ] ] = []);
  let declined_why payload =
    let m = { module_name = "P"; type_declarations = [ anonymous "u" [ ("A", []); ("B", [ payload ]) ] ]; definitions = []; expects = 0; imports = [] } in
    let o = Options.decide ~cut_over_options:[] ~compared:[] ~cut_over:[] ~modules:[ (m, Checked_types.index [], []) ] in
    (List.map fst o.unions, List.map fst o.declined)
  in
  check "a record payload type: declined, named" (declined_why (node (Type_record [ { field_name = "f"; field_type = u8 } ])) = ([], [ "P.u" ]));
  check "a union payload written in place: declined" (declined_why (node (Type_tag_union [ { tag_name = "X"; payload_types = [] } ])) = ([], [ "P.u" ]));
  check "a type-variable payload: declined" (declined_why (node (Type_variable "a")) = ([], [ "P.u" ]));
  check "an applied payload (List(U8)): an option"
    (declined_why (node (Type_apply { constructor = "List"; arguments = [ u8 ] })) = ([ "P.u" ], []));
  check "a union the Roc names (not anonymous): none" (options_of [ anonymous ~named_for:None "u" [ ("NoStep", []); ("Stepped", [ step ]) ] ] = []);
  check "in a cut-over module: none" (options_of ~cut_over:[ "P" ] [ postfix ] = []);
  let compared_options compared =
    let m = { module_name = "P"; type_declarations = [ postfix ]; definitions = []; expects = 0; imports = [] } in
    List.map fst (Options.decide ~cut_over_options:[] ~compared ~cut_over:[] ~modules:[ (m, Checked_types.index [], []) ]).unions
  in
  check "a union the run compares with ==: none, it stays plain" (compared_options [ "P.postfix_no_step_stepped" ] = []);
  check "another type compared: an option" (compared_options [ "P.other" ] = [ "P.postfix_no_step_stepped" ]);
  let built_with argument = [ { definition_span = None; definition_name = "g"; annotation = None; definition_value = node (Call { callee = node (Tag "Stepped"); arguments = [ argument ] }) } ] in
  check "a tag built with a record literal: none" (options_of ~reached:(built_with (node (Record { base = None; fields = [] }))) [ postfix ] = []);
  check "built with a plain value: an option" (options_of ~reached:(built_with (variable "s")) [ postfix ] = [ "P.postfix_no_step_stepped" ]);
  let matched_with payload =
    [ { definition_span = None; definition_name = "g"; annotation = None;
        definition_value = node (Match { scrutinee = variable "x"; branches = [ { pattern = node (Tag_pattern { tag = "Stepped"; payloads = [ payload ] }); guard = None; body = variable "x" } ] }) } ]
  in
  check "a tag matched with a record pattern: none" (options_of ~reached:(matched_with (node (Record_pattern []))) [ postfix ] = []);
  check "matched with a binding: an option" (options_of ~reached:(matched_with (node (Binding "s"))) [ postfix ] = [ "P.postfix_no_step_stepped" ]);
  (* The translation consults the decision. *)
  let options_environment ?(types = []) () =
    let m = { module_name = "M"; type_declarations = [ postfix ]; definitions = []; expects = 0; imports = [] } in
    let declared = Equality.declared_types [ m ] in
    { (environment ~types ()) with
      equality_declared = declared;
      declared_unions = [ ("M.postfix_no_step_stepped", [ "NoStep"; "Stepped" ]) ];
      options = Options.decide ~cut_over_options:[] ~compared:[] ~cut_over:[] ~modules:[ (m, Checked_types.index [], []) ] }
  in
  let union_text = "[NoStep, Stepped(Ast.Step)]" in
  let translated environment e = Translate.expression environment e in
  check "the payload's tag is Some"
    (translated (options_environment ~types:[ (5, union_text) ] ()) (node ~line:5 (Call { callee = node (Tag "Stepped"); arguments = [ variable "s" ] })) = Some "Some (s)");
  check "the bare tag is None" (translated (options_environment ~types:[ (5, union_text) ] ()) (node ~line:5 (Tag "NoStep")) = Some "None");
  check "untyped, the tag's one union decides" (translated (options_environment ()) (node (Tag "NoStep")) = Some "None");
  check "the declaration is the payload's option"
    (Translate.type_declaration (options_environment ()) postfix
     |> Option.map (fun text -> contains_text text "postfix_no_step_stepped = " && contains_text text "Ast.step option" && not (contains_text text "Stepped"))
     = Some true);
  check "a typed tag of a declared union that is no option keeps its constructor"
    (let plain = anonymous "mode" [ ("NoStep", []); ("Stepped", [ step ]); ("Extra", []) ] in
     let m = { module_name = "M"; type_declarations = [ postfix; plain ]; definitions = []; expects = 0; imports = [] } in
     let declared = Equality.declared_types [ m ] in
     let environment =
       { (environment ~types:[ (5, "[Extra, NoStep, Stepped(Ast.Step)]") ] ()) with
         equality_declared = declared;
         options = Options.decide ~cut_over_options:[] ~compared:[] ~cut_over:[] ~modules:[ (m, Checked_types.index [], []) ] }
     in
     List.map fst environment.options.unions = [ "M.postfix_no_step_stepped" ]
     && translated environment (node ~line:5 (Tag "NoStep")) = Some "No_step");
  check "untyped, a tag an option and another union share: refused"
    (let environment = { (options_environment ()) with declared_unions = [ ("M.postfix_no_step_stepped", [ "NoStep"; "Stepped" ]); ("M.other", [ "NoStep"; "Other" ]) ] } in
     translated environment (node (Tag "NoStep")) = None
     && kinds environment = [ Refusal.Option_tag_ambiguous { tag = "NoStep"; candidates = [ "M.postfix_no_step_stepped"; "M.other" ] } ]);
  check "untyped, a tag two options share in one role: that role"
    (let environment = { (options_environment ()) with declared_unions = [ ("M.postfix_no_step_stepped", [ "NoStep"; "Stepped" ]); ("M.other", [ "NoStep"; "Got" ]) ] } in
     let environment = { environment with options = { environment.options with Options.unions = environment.options.unions @ [ ("M.other", { Options.some_tag = "Got"; none_tag = "NoStep"; payload_type = step }) ] } } in
     translated environment (node (Tag "NoStep")) = Some "None");
  check "the record-literal forms are options.ml's: a tag built with a record literal"
    (Options.inline_record_build (node (Call { callee = node (Tag "Local"); arguments = [ node (Record { base = None; fields = [] }) ] })) = Some "Local");
  check "Ok built with a record literal is no inline record"
    (Options.inline_record_build (node (Call { callee = node (Tag "Ok"); arguments = [ node (Record { base = None; fields = [] }) ] })) = None);
  let pattern_environment = options_environment () in
  check "a pattern's payload tag is Some"
    (Translate.pattern pattern_environment (node (Tag_pattern { tag = "Stepped"; payloads = [ node (Binding "s") ] })) = Some "Some (s)");
  let typed_patterns = options_environment ~types:[] () in
  let typed_pattern_environment =
    { typed_patterns with
      (* A plain union holding NoStep too, so only the checked type can tell. *)
      declared_unions = typed_patterns.declared_unions @ [ ("M.other", [ "NoStep"; "Other" ]) ];
      types =
        Checked_types.index
          [ { Checked_types.category = Checked_types.Pattern; tag = "test"; span = Some { Span.start = { line = 9; column = 1 }; stop = { line = 9; column = 2 } }; type_text = union_text } ] }
  in
  check "a typed pattern's bare tag is None"
    (Translate.pattern typed_pattern_environment (node ~line:9 (Tag_pattern { tag = "NoStep"; payloads = [] })) = Some "None");
  check "nested: a tuple of an option's tag and a binding"
    (Translate.pattern typed_pattern_environment (node (Tuple_pattern [ node ~line:9 (Tag_pattern { tag = "NoStep"; payloads = [] }); node (Binding "x") ])) = Some "(None, x)");
  check "nested: alternatives of both tags"
    (Translate.pattern typed_pattern_environment
       (node (Alternatives [ node ~line:9 (Tag_pattern { tag = "NoStep"; payloads = [] }); node ~line:9 (Tag_pattern { tag = "Stepped"; payloads = [ node Wildcard ] }) ]))
     = Some "(None | Some (_))");
  (* A builtin's result is the library's result, whatever its shape: the
     run writing some `Try(_, [NotFound])` as an option doesn't make
     `find_first`'s one (KavaTypingAliases' `expansion`). *)
  let not_found_options =
    { (environment ()) with
      options = { Options.empty with option_error_tags = [ "NotFound" ] };
      types =
        Checked_types.index
          [ { Checked_types.category = Checked_types.Pattern; tag = "test"; span = Some { Span.start = { line = 9; column = 1 }; stop = { line = 9; column = 2 } }; type_text = "Try(Str, [NotFound])" } ] }
  in
  let ok_pattern = node ~line:9 (Tag_pattern { tag = "Ok"; payloads = [ node (Binding "v") ] }) in
  check "a builtin's Ok stays Ok where the run's shape is an option" (Translate.pattern ~builtin:"List.find_first" not_found_options ok_pattern = Some "Ok (v)");
  check "near miss: no builtin, the option's Some" (Translate.pattern not_found_options ok_pattern = Some "Some (v)");
  (* And through a name bound to the call (`named = xs.find_first(p)`, `match named`). *)
  let named_match scrutinee_name =
    let found = node (Method_call { receiver = node ~line:7 (Variable { qualifier = None; base = "xs" }); method_name = "find_first"; arguments = [ variable "p" ] }) in
    let body =
      node
        (Block
           [ node (Let { pattern = node (Binding "named"); bound = found });
             node (Let { pattern = node (Binding "other"); bound = variable "xs" });
             node
               (Expression_statement
                  (node
                     (Match
                        { scrutinee = variable scrutinee_name;
                          branches =
                            [ { pattern = ok_pattern; guard = None; body = variable "v" };
                              { pattern = node (Tag_pattern { tag = "Err"; payloads = [ node Wildcard ] }); guard = None; body = node (String_literal [ Text "none" ]) } ] }))) ])
    in
    let e = { not_found_options with types = Checked_types.index [] } in
    let e =
      { e with
        types =
          Checked_types.index
            [ { Checked_types.category = Checked_types.Pattern; tag = "test"; span = Some { Span.start = { line = 9; column = 1 }; stop = { line = 9; column = 2 } }; type_text = "Try(Str, [NotFound])" };
              { Checked_types.category = Checked_types.Expression; tag = "test"; span = Some { Span.start = { line = 7; column = 1 }; stop = { line = 7; column = 2 } }; type_text = "List(Str)" } ] }
    in
    match Translate.definition e { definition_span = None; definition_name = "f";
        annotation = Some (node (Type_function { parameters = [ node (Type_apply { constructor = "List"; arguments = [ node (Type_name "Str") ] }); u8 ]; result = node (Type_name "Str") }));
        definition_value = node (Lambda { parameters = [ node (Binding "xs"); node (Binding "p") ]; body }) } with
    | Some (_, text) -> text
    | None -> "refused: " ^ String.concat "; " (List.map (fun (r : Refusal.t) -> Refusal.kind_text r.kind) (Refusal.all e.refusals))
  in
  (* A builtin's result given as the function's: its error, the library's
     own variant (Rlist.find_first_error), becomes the function's tag. *)
  let given_text body =
    let e =
      { (environment ()) with
        types =
          Checked_types.index
            [ { Checked_types.category = Checked_types.Expression; tag = "test"; span = Some { Span.start = { line = 8; column = 1 }; stop = { line = 8; column = 2 } }; type_text = "Try(Str, [NotFound])" };
              { Checked_types.category = Checked_types.Expression; tag = "test"; span = Some { Span.start = { line = 7; column = 1 }; stop = { line = 7; column = 2 } }; type_text = "List(Str)" } ] }
    in
    match Translate.definition e { definition_span = None; definition_name = "f";
        annotation = Some (node (Type_function { parameters = [ node (Type_apply { constructor = "List"; arguments = [ node (Type_name "Str") ] }); u8 ];
                                                 result = node (Type_apply { constructor = "Try"; arguments = [ node (Type_name "Str"); node (Type_tag_union [ { tag_name = "NotFound"; payload_types = [] } ]) ] }) }));
        definition_value = node (Lambda { parameters = [ node (Binding "xs"); node (Binding "p") ]; body }) } with
    | Some (_, text) -> text
    | None -> "refused: " ^ String.concat "; " (List.map (fun (r : Refusal.t) -> Refusal.kind_text r.kind) (Refusal.all e.refusals))
  in
  check "a builtin's result given as the function's takes the function's tag"
    (contains_text (given_text (node ~line:8 (Method_call { receiver = node ~line:7 (Variable { qualifier = None; base = "xs" }); method_name = "find_first"; arguments = [ variable "p" ] })))
       "(Result.map_error (fun _ -> Not_found) ");
  check "near miss: a function of the run's result is given as it is"
    (not (contains_text (given_text (node ~line:8 (Call { callee = node (Variable { qualifier = Some "M"; base = "g" }); arguments = [ variable "p" ] }))) "map_error"));
  check "a name bound to a builtin's call: its Ok stays Ok" (contains_text (named_match "named") "| Ok (v) ->");
  check "near miss: a name bound to no builtin's call: the option's Some" (contains_text (named_match "other") "| Some (v) ->");
  (* Pass 3's dead-tag step (Dead_tags.remove): which tags no code builds go,
     each rule beside a near miss. The union [Live, Dead(Str)] in module P. *)
  let reason = anonymous "reason" [ ("Live", []); ("Dead", [ node (Type_name "Str") ]) ] in
  let defined ?annotation name value = { definition_span = None; definition_name = name; annotation; definition_value = value } in
  let builds tag = defined "builder" (node (Tag tag)) in
  let arm tag = { pattern = node (Tag_pattern { tag; payloads = (if tag = "Dead" then [ node (Binding "why") ] else []) }); guard = None; body = variable "x" } in
  let matcher arms = defined "matcher" (node (Match { scrutinee = variable "r"; branches = arms })) in
  let prune ?(cut_over = []) ?(entries = []) ?(decls = [ reason ]) ?(module_name = "P") ?(records = []) reached =
    let m = { module_name; type_declarations = decls; definitions = reached; expects = 0; imports = [] } in
    Dead_tags.remove ~cut_over ~entries ~modules:[ (m, Checked_types.index records, reached) ]
  in
  let dead_of ?cut_over ?entries ?decls ?records reached = (snd (prune ?cut_over ?entries ?decls ?records reached)).dead_tags in
  check "a tag no code builds is dead" (dead_of [ builds "Live" ] = [ "Dead" ]);
  check "near miss: a tag built (bare or called) is live" (dead_of [ builds "Live"; builds "Dead" ] = []);
  check "a union the Roc names (not anonymous): its tags stay"
    (dead_of ~decls:[ anonymous ~named_for:None "reason" [ ("Live", []); ("Dead", []) ] ] [ builds "Live" ] = []);
  check "a tag a named union holds too: it stays"
    (dead_of ~decls:[ reason; anonymous ~named_for:None "other" [ ("Dead", []); ("Else", []) ] ] [ builds "Live"; builds "Else" ] = []);
  check "in a cut-over module: it stays" (dead_of ~cut_over:[ "P" ] [ builds "Live" ] = []);
  let entry annotation = defined ?annotation "entry" (node (Tag "Live")) in
  check "an entry point's annotation reaches the union: it stays"
    (dead_of ~entries:[ ("P", "entry") ] [ entry (Some (node (Type_function { parameters = [ node (Type_name "P.reason") ]; result = u8 }))) ] = []);
  check "near miss: an entry point's annotation that doesn't reach it: dead"
    (dead_of ~entries:[ ("P", "entry") ] [ entry (Some (node (Type_function { parameters = [ u8 ]; result = u8 }))) ] = [ "Dead" ]);
  check "an entry point with no annotation: every unbuilt tag stays" (dead_of ~entries:[ ("P", "entry") ] [ entry None ] = []);
  check "every tag of a union unbuilt: they stay" (dead_of [] = []);
  check "pruned, two unions would be one: it stays"
    (dead_of ~decls:[ reason; anonymous "other" [ ("Live", []) ] ] [ builds "Live" ] = []);
  check "an arm that needs the tag goes; the match keeps the rest"
    (match prune [ builds "Live"; matcher [ arm "Live"; arm "Dead" ] ] with
     | [ (m, _, reached) ], { dead_tags = [ "Dead" ]; _ } ->
       let arms (d : definition) = match d.definition_value.shape with Match { branches; _ } -> List.map (fun (b : branch) -> Dead_tags.pattern_tags b.pattern) branches | _ -> [] in
       List.map arms (List.filter (fun (d : definition) -> d.definition_name = "matcher") reached) = [ [ [ "Live" ] ] ]
       && List.map arms (List.filter (fun (d : definition) -> d.definition_name = "matcher") m.definitions) = [ [ [ "Live" ] ] ]
       && (match m.type_declarations with
           | [ { definition = { shape = Type_tag_union [ { tag_name = "Live"; _ } ]; _ }; _ } ] -> true
           | _ -> false)
     | _ -> false);
  let alternatives = { pattern = node (Alternatives [ node (Tag_pattern { tag = "Live"; payloads = [] }); node (Tag_pattern { tag = "Dead"; payloads = [ node Wildcard ] }) ]); guard = None; body = variable "x" } in
  check "one alternative of several names it: it stays"
    (dead_of [ builds "Live"; matcher [ alternatives; arm "Live" ] ] = []);
  check "near miss: an arm that needs it inside a record pattern goes"
    (dead_of [ builds "Live"; matcher [ { pattern = node (Record_pattern [ ("f", node (Tag_pattern { tag = "Dead"; payloads = [ node Wildcard ] })) ]); guard = None; body = variable "x" }; arm "Live" ] ]
     = [ "Dead" ]);
  check "kept in one place, kept where an arm comes to stay (the rules settle)"
    (let three = anonymous "reason" [ ("Live", []); ("D1", []); ("D2", []) ] in
     let both = { pattern = node (Alternatives [ node (Tag_pattern { tag = "D1"; payloads = [] }); node (Tag_pattern { tag = "D2"; payloads = [] }) ]); guard = None; body = variable "x" } in
     let let_d1 = defined "g" (node (Block [ node (Let { pattern = node (Tag_pattern { tag = "D1"; payloads = [] }); bound = variable "r" }) ])) in
     dead_of ~decls:[ three ] [ builds "Live"; let_d1; matcher [ both; arm "Live" ] ] = []);
  let typed_matcher catch_all = defined "matcher" (node (Match { scrutinee = node ~line:9 (Variable { qualifier = None; base = "r" }); branches = [ arm "Live"; { pattern = catch_all; guard = None; body = variable "y" } ] })) in
  let scrutinee_record = { Checked_types.category = Checked_types.Expression; tag = "test"; span = Some { Span.start = { line = 9; column = 1 }; stop = { line = 9; column = 2 } }; type_text = "[Live, Dead(Str)]" } in
  check "a catch-all arm that stays may stand for it: it stays"
    (dead_of ~records:[ scrutinee_record ] [ builds "Live"; typed_matcher (node Wildcard) ] = []);
  check "a catch-all of no known type: it stays" (dead_of [ builds "Live"; typed_matcher (node (Binding "other")) ] = []);
  check "near miss: a catch-all whose own type holds no dead tag: dead"
    (dead_of
       ~records:[ scrutinee_record; { Checked_types.category = Checked_types.Pattern; tag = "test"; span = Some { Span.start = { line = 10; column = 1 }; stop = { line = 10; column = 2 } }; type_text = "U8" } ]
       [ builds "Live"; typed_matcher (node ~line:10 (Binding "other")) ]
     = [ "Dead" ]);
  check "near miss: an Err arm whose payload needs it goes"
    (dead_of [ builds "Live"; matcher [ { pattern = node (Tag_pattern { tag = "Err"; payloads = [ node (Tag_pattern { tag = "Dead"; payloads = [ node Wildcard ] }) ] }); guard = None; body = variable "x" }; arm "Live" ] ]
     = [ "Dead" ]);
  check "a let's pattern names it: it stays"
    (dead_of [ builds "Live"; defined "g" (node (Block [ node (Let { pattern = node (Tag_pattern { tag = "Dead"; payloads = [ node Wildcard ] }); bound = variable "r" }) ])) ] = []);
  check "every arm of a match would go: it stays" (dead_of [ builds "Live"; matcher [ arm "Dead" ] ] = []);
  check "the checked types lose the dead tag"
    (let records = [ { Checked_types.category = Checked_types.Expression; tag = "test"; span = Some { Span.start = { line = 3; column = 1 }; stop = { line = 3; column = 2 } }; type_text = "Try(U8, [Live, Dead(Str)])" } ] in
     let m = { module_name = "P"; type_declarations = [ reason ]; definitions = []; expects = 0; imports = [] } in
     match Dead_tags.remove ~cut_over:[] ~entries:[] ~modules:[ (m, Checked_types.index records, [ builds "Live" ]) ] with
     | [ (_, index, _) ], _ ->
       Checked_types.expression_type index { Span.start = { line = 3; column = 1 }; stop = { line = 3; column = 2 } }
       = Some (Checked_type.parse "Try(U8, [Live])")
     | _ -> false);
  (* Pass 3's Try rule (Options.decide): a Try whose error is one bare tag
     is an option, each rule beside a near miss. P.f_error is [Missing]. *)
  let lone = anonymous "f_error" [ ("Missing", []) ] in
  let at line = Some { Span.start = { line; column = 1 }; stop = { line; column = 2 } } in
  let typed_records ?(category = Checked_types.Expression) pairs =
    List.map (fun (line, type_text) -> { Checked_types.category; tag = "test"; span = at line; type_text }) pairs
  in
  let lone_try = "Try(U8, [Missing])" in
  let decided ?(compared = []) ?(cut_over = []) ?(decls = [ lone ]) ?(records = []) reached =
    let m = { module_name = "P"; type_declarations = decls; definitions = reached; expects = 0; imports = [] } in
    let hand = List.map (fun n -> ({ module_name = n; type_declarations = []; definitions = []; expects = 0; imports = [] }, Checked_types.index [], [])) cut_over in
    let o = Options.decide ~cut_over_options:[] ~compared ~cut_over ~modules:((m, Checked_types.index records, reached) :: hand) in
    (o.option_error_tags, List.map fst o.error_tags_declined)
  in
  check "a lone bare error tag of the run's own union: its Try is an option" (decided [] = ([ "Missing" ], []));
  check "near miss: two error tags: no option" (decided ~decls:[ anonymous "f_error" [ ("Missing", []); ("Other", []) ] ] [] = ([], []));
  check "near miss: a lone tag with a payload: no option" (decided ~decls:[ anonymous "f_error" [ ("Missing", [ u8 ]) ] ] [] = ([], []));
  check "a union the run doesn't own is that tag alone: declined"
    (decided ~decls:[ lone; anonymous ~named_for:None "named" [ ("Missing", []) ] ] [] = ([], [ "Missing" ]));
  check "the run compares the union: declined" (decided ~compared:[ "P.f_error" ] [] = ([], [ "Missing" ]));
  let use value = [ defined "g" value ] in
  let try_of line = node ~line (Call { callee = variable "f"; arguments = [] }) in
  check "a `?` on it: declined"
    (decided ~records:(typed_records [ (4, lone_try) ]) (use (node (Try_or_return (try_of 4)))) = ([], [ "Missing" ]));
  check "near miss: a `?` on a Try of another tag declines only that tag"
    (decided ~records:(typed_records [ (4, "Try(U8, [Other])") ]) (use (node (Try_or_return (try_of 4)))) = ([ "Missing" ], []));
  check "an Err built from a value: declined"
    (decided ~records:(typed_records [ (5, lone_try) ]) (use (node ~line:5 (Call { callee = node (Tag "Err"); arguments = [ variable "e" ] })))
     = ([], [ "Missing" ]));
  check "near miss: an Err built from the tag: an option"
    (decided ~records:(typed_records [ (5, lone_try) ]) (use (node ~line:5 (Call { callee = node (Tag "Err"); arguments = [ node (Tag "Missing") ] })))
     = ([ "Missing" ], []));
  let err_arm payload =
    use (node (Match { scrutinee = variable "r"; branches = [ { pattern = node ~line:6 (Tag_pattern { tag = "Err"; payloads = [ payload ] }); guard = None; body = variable "x" } ] }))
  in
  let pattern_records = typed_records ~category:Checked_types.Pattern [ (6, lone_try) ] in
  check "an Err arm binding the error: declined" (decided ~records:pattern_records (err_arm (node (Binding "e"))) = ([], [ "Missing" ]));
  check "near miss: an Err arm of the tag: an option"
    (decided ~records:pattern_records (err_arm (node (Tag_pattern { tag = "Missing"; payloads = [] }))) = ([ "Missing" ], []));
  check "a method reads it: declined"
    (decided ~records:(typed_records [ (4, lone_try) ]) (use (node (Method_call { receiver = try_of 4; method_name = "is_ok"; arguments = [] }))) = ([], [ "Missing" ]));
  check "a builtin reads it: declined"
    (decided ~records:(typed_records [ (4, lone_try) ])
       (use (node (Call { callee = node (Variable { qualifier = Some "Try"; base = "is_ok" }); arguments = [ try_of 4 ] }))) = ([], [ "Missing" ]));
  check "an operator reads it: declined"
    (decided ~records:(typed_records [ (4, lone_try) ]) (use (node (Binary { operator = Equal; left = try_of 4; right = variable "y" })))
     = ([], [ "Missing" ]));
  check "Ok passed as a function: declined"
    (decided ~records:(typed_records [ (4, "U8 -> " ^ lone_try) ]) (use (node (Call { callee = variable "map"; arguments = [ node ~line:4 (Tag "Ok") ] }))) = ([], [ "Missing" ]));
  (* A method's result given as the function's own result
     (`tracked_of = |path, v| path.find_first(...)`): the library's result. *)
  let method_result body = [ defined "g" (node (Lambda { parameters = [ node (Binding "xs") ]; body })) ] in
  let found_at line = node ~line (Method_call { receiver = variable "xs"; method_name = "find_first"; arguments = [ variable "p" ] }) in
  check "a method's result given as the function's: declined"
    (decided ~records:(typed_records [ (4, lone_try) ]) (method_result (found_at 4)) = ([], [ "Missing" ]));
  check "and in a branch's result position too"
    (decided ~records:(typed_records [ (4, lone_try) ])
       (method_result (node (If { condition = variable "c"; then_branch = found_at 4; else_branch = Some (node (Call { callee = node (Tag "Err"); arguments = [ node (Tag "Missing") ] })) })))
     = ([], [ "Missing" ]));
  check "near miss: a method's result matched, not given: an option"
    (decided ~records:(typed_records [ (4, lone_try) ])
       (method_result
          (node
             (Match
                { scrutinee = found_at 4;
                  branches = [ { pattern = node (Tag_pattern { tag = "Ok"; payloads = [ node (Binding "v") ] }); guard = None; body = variable "v" };
                               { pattern = node (Tag_pattern { tag = "Err"; payloads = [ node Wildcard ] }); guard = None; body = variable "d" } ] })))
     = ([ "Missing" ], []));
  check "a cut-over module's function takes it: declined"
    (decided ~cut_over:[ "Q" ] ~records:(typed_records [ (4, lone_try) ])
       (use (node (Call { callee = node (Variable { qualifier = Some "Q"; base = "h" }); arguments = [ try_of 4 ] }))) = ([], [ "Missing" ]));
  check "near miss: a function of the run takes it: an option"
    (decided ~records:(typed_records [ (4, lone_try) ])
       (use (node (Call { callee = node (Variable { qualifier = Some "P"; base = "h" }); arguments = [ try_of 4 ] }))) = ([ "Missing" ], []));
  (* The translation consults the decision: the type, Ok and Err, and arms. *)
  let try_environment ?(types = []) ?(pattern_types = []) () =
    let two = anonymous "two_error" [ ("Missing2", []); ("Other", []) ] in
    let m = { module_name = "M"; type_declarations = [ lone; two ]; definitions = []; expects = 0; imports = [] } in
    let base = environment () in
    { base with
      types = Checked_types.index (typed_records types @ typed_records ~category:Checked_types.Pattern pattern_types);
      equality_declared = Equality.declared_types [ m ];
      options = Options.decide ~cut_over_options:[] ~compared:[] ~cut_over:[] ~modules:[ (m, Checked_types.index [], []) ] }
  in
  let try_type error = node (Type_apply { constructor = "Try"; arguments = [ u8; node (Type_name error) ] }) in
  check "the Try's type is the ok type's option" (Translate.type_text (try_environment ()) (try_type "M.f_error") = Some "int option");
  check "near miss: a Try of two error tags stays a result" (Translate.type_text (try_environment ()) (try_type "M.two_error") = Some "(int, two_error) result");
  let ok_x line = node ~line (Call { callee = node (Tag "Ok"); arguments = [ variable "x" ] }) in
  check "Ok x is Some x" (Translate.expression (try_environment ~types:[ (7, lone_try) ] ()) (ok_x 7) = Some "Some (x)");
  check "Err Tag is None"
    (Translate.expression (try_environment ~types:[ (7, lone_try) ] ()) (node ~line:7 (Call { callee = node (Tag "Err"); arguments = [ node (Tag "Missing") ] })) = Some "None");
  check "near miss: Ok of a two-tag error's Try stays Ok"
    (Translate.expression (try_environment ~types:[ (7, "Try(U8, [Missing2, Other])") ] ()) (ok_x 7) = Some "Ok (x)");
  check "an Ok arm is Some, an Err arm None"
    (let environment = try_environment ~pattern_types:[ (8, lone_try) ] () in
     Translate.pattern environment (node ~line:8 (Tag_pattern { tag = "Ok"; payloads = [ node (Binding "v") ] })) = Some "Some (v)"
     && Translate.pattern environment (node ~line:8 (Tag_pattern { tag = "Err"; payloads = [ node (Tag_pattern { tag = "Missing"; payloads = [] }) ] })) = Some "None");
  (* Pass 4, faults (faults.ml): which functions raise Fault, each rule
     beside its near miss, then the order proof. *)
  let fault_try = node (Type_apply { constructor = "Try"; arguments = [ u8; node (Type_name "M.Problem") ] }) in
  let other_try = node (Type_apply { constructor = "Try"; arguments = [ u8; node (Type_name "M.Other") ] }) in
  let fault_function ?(result = fault_try) name body = function_definition ~result name "x" body in
  let call_in ?(qualifier = "M") name arguments = node (Call { callee = node (Variable { qualifier = Some qualifier; base = name }); arguments }) in
  let tried e = node (Try_or_return e) in
  let ok e = node (Call { callee = node (Tag "Ok"); arguments = [ e ] }) in
  let err e = node (Call { callee = node (Tag "Err"); arguments = [ e ] }) in
  let fails = fault_function "f" (err (variable "x")) in
  let module_of ?(name = "M") definitions = { module_name = name; type_declarations = []; definitions; expects = 0; imports = [] } in
  let decided ?(entries = []) ?(others = []) definitions =
    Faults.decide ~cut_over:[] ~entries ~fragments:[] ~modules:((module_of definitions, definitions) :: List.map (fun (m, ds) -> (module_of ~name:m ds, ds)) others)
  in
  let raising t = List.sort compare (List.map fst t.Faults.raising_functions) in
  check "f called only as `f(x)?` in a host raises; the host catches"
    (let t = decided [ fails; fault_function "h" (ok (tried (call_in "f" [ variable "x" ]))) ] in
     raising t = [ "M.f" ] && List.map fst t.catching_functions = [ "M.h" ]);
  check "f returned unchanged in a host's result position raises"
    (raising (decided [ fails; fault_function "h" (call_in "f" [ variable "x" ]) ]) = [ "M.f" ]);
  check "near miss: a caller that binds f's result keeps f a result"
    (raising
       (decided
          [ fails;
            fault_function "h"
              (node (Block [ node (Let { pattern = node (Binding "y"); bound = call_in "f" [ variable "x" ] }); node (Expression_statement (variable "y")) ])) ])
     = []);
  check "near miss: a call from another module keeps f a result"
    (raising (decided ~others:[ ("N", [ fault_function "h" (ok (tried (call_in "f" [ variable "x" ]))) ]) ] [ fails ]) = []);
  (* f is called with `?` in a host either way, so a value read is the
     only thing that can keep it a result. *)
  let calls_and_reads ~read_as_value =
    fault_function "h"
      (ok
         (call_in "g"
            [ tried (call_in "f" [ variable "x" ]); (if read_as_value then node (Variable { qualifier = Some "M"; base = "f" }) else variable "x") ]))
  in
  check "f called with `?` and also read as a value keeps it a result"
    (let t = decided [ fails; calls_and_reads ~read_as_value:true ] in
     raising t = [] && List.exists (fun (k, why) -> k = "M.f" && contains_text why "read as a value") t.results_kept);
  check "near miss: f only called with `?` raises" (raising (decided [ fails; calls_and_reads ~read_as_value:false ]) = [ "M.f" ]);
  check "near miss: f's `?` inside a lambda keeps it a result"
    (raising (decided [ fails; fault_function "h" (node (Lambda { parameters = []; body = tried (call_in "f" [ variable "x" ]) })) ]) = []);
  check "near miss: an entry point keeps its result" (raising (decided ~entries:[ ("M", "f") ] [ fails; fault_function "h" (ok (tried (call_in "f" [ variable "x" ]))) ]) = []);
  check "near miss: a host of another error type keeps f a result"
    (raising (decided [ fails; fault_function "h" (ok (tried (call_in "f" [ variable "x" ]))); fault_function ~result:other_try "k" (ok (tried (call_in "f" [ variable "x" ]))) ]) = []);
  (* The rules the review found unpinned, each beside its near miss. *)
  let host_of_f = fault_function "h" (ok (tried (call_in "f" [ variable "x" ]))) in
  check "a fragment keeps its result"
    (raising (Faults.decide ~cut_over:[] ~entries:[] ~fragments:[ ("M", "f") ] ~modules:[ (module_of [ fails; host_of_f ], [ fails; host_of_f ]) ]) = []);
  check "near miss: a fragment elsewhere changes nothing"
    (raising (Faults.decide ~cut_over:[] ~entries:[] ~fragments:[ ("M", "other") ] ~modules:[ (module_of [ fails; host_of_f ], [ fails; host_of_f ]) ]) = [ "M.f" ]);
  let with_types type_declarations definitions =
    Faults.decide ~cut_over:[] ~entries:[] ~fragments:[] ~modules:[ ({ (module_of definitions) with type_declarations }, definitions) ]
  in
  let union name tags =
    { type_declaration_span = None; named_for = None; type_kind = Alias; type_name = name; type_parameters = [];
      definition = node (Type_tag_union (List.map (fun t -> { tag_name = t; payload_types = [] }) tags)) }
  in
  let declared = [ fails; host_of_f; function_definition "y" "x" (variable "x") ] in
  check "a module declaring a tag Fault keeps its results" (raising (with_types [ union "Kind" [ "Fault"; "Other" ] ] declared) = []);
  check "a module defining or_fault keeps its results"
    (raising (with_types [] [ fails; host_of_f; function_definition "or_fault" "x" (variable "x") ]) = []);
  check "near miss: other tags and names change nothing" (raising (with_types [ union "Kind" [ "Faulty"; "Other" ] ] declared) = [ "M.f" ]);
  (* The fault type: the majority error type, whatever comes first. *)
  let other_function name = fault_function ~result:other_try name (err (variable "x")) in
  check "the majority error type wins though a minority function comes first"
    (raising (decided [ other_function "o"; fails; host_of_f ]) = [ "M.f" ]);
  check "near miss: with the minority the majority, f keeps its result"
    (raising (decided [ other_function "o"; other_function "p"; other_function "q"; fails; host_of_f ]) = []);
  check "a tie goes to the type whose text sorts first (M.Other), whatever the order"
    (let t = decided [ fails; host_of_f; other_function "o"; other_function "p" ] in
     raising t = [] && List.exists (fun (k, why) -> k = "M.f" && contains_text why "fault type M.Other") t.results_kept);
  let variable_try = node (Type_apply { constructor = "Try"; arguments = [ u8; node (Type_variable "e") ] }) in
  check "a type-variable error declines with why, never a fault type"
    (let t = decided [ fault_function ~result:variable_try "f" (err (variable "x")); fault_function ~result:variable_try "h" (ok (tried (call_in "f" [ variable "x" ]))) ] in
     raising t = [] && List.exists (fun (k, why) -> k = "M.f" && contains_text why "type variable") t.results_kept);
  let tag_try = node (Type_apply { constructor = "Try"; arguments = [ u8; node (Type_name "M.Missing") ] }) in
  check "a one-bare-tag error declines with why (options.ml's shape)"
    (let t =
       with_types [ union "Missing" [ "Missing" ] ]
         [ fault_function ~result:tag_try "f" (err (node (Tag "Missing"))); fault_function ~result:tag_try "h" (ok (tried (call_in "f" [ variable "x" ]))) ]
     in
     raising t = [] && List.exists (fun (k, why) -> k = "M.f" && contains_text why "one bare tag") t.results_kept);
  check "near miss: a two-tag error is a fault type"
    (raising
       (with_types [ union "Missing" [ "Missing"; "Other" ] ]
          [ fault_function ~result:tag_try "f" (err (node (Tag "Missing"))); fault_function ~result:tag_try "h" (ok (tried (call_in "f" [ variable "x" ]))) ])
     = [ "M.f" ]);
  (* The raising form's text. *)
  let host = fault_function "h" (ok (variable "x")) in
  let faults = decided [ fails; host; fault_function "k" (ok (tried (call_in "f" [ variable "x" ]))) ] in
  let fault_environment ?(totality = Totality.empty) () =
    let environment = { (environment ()) with faults; totality } in
    environment.current_definition.in_raising_form <- true;
    environment
  in
  check "in the raising form, a raising function's `?` is its call"
    (Translate.expression (fault_environment ()) (tried (call_in "f" [ variable "a" ])) = Some "(f (a))");
  check "near miss: another Try's `?` is its value or its Err raised"
    (Translate.expression (fault_environment ()) (tried (call_in "g" [ variable "a" ])) = Some "(or_fault ((g (a))))");
  check "a result position's Ok is its value, its Err a raise"
    (Translate.tail (fault_environment ()) (ok (variable "x")) = Some "x"
     && Translate.tail (fault_environment ()) (err (variable "x")) = Some "(raise (Fault (x)))");
  check "near miss: outside the raising form Ok stays Ok" (Translate.tail (environment ()) (ok (variable "x")) = Some "Ok (x)");
  check "a raising function gives its Ok type and raises its Err"
    (match Translate.definition { (environment ()) with faults } fails with
     | Some (_, text) -> contains_text text "f (x : int) : int =" && contains_text text "raise (Fault (x))"
     | None -> false);
  check "a catching host gives its Try and turns a Fault into its Error"
    (match Translate.definition { (environment ()) with faults } (fault_function "k" (ok (tried (call_in "f" [ variable "x" ])))) with
     | Some (_, text) -> contains_text text "| exception Fault error -> Error error" && not (contains_text text "Early_return")
     | None -> false);
  (* The result position's one home (Faults.result_step and block_step):
     decide's propagating calls and the raising form's text read it alike. *)
  let statement_of e = node (Expression_statement e) in
  let returning e = node (Block [ node (Return e) ]) in
  let after_a_returning_if = call_in "f" [ variable "c" ] in
  let in_a_returning_branch = call_in "f" [ variable "b" ] in
  let returned_by_the_if = call_in "f" [ variable "a" ] in
  let every_step =
    node
      (Block
         [ statement_of (node (If { condition = variable "p"; then_branch = returning returned_by_the_if; else_branch = None }));
           statement_of
             (node
                (Match
                   { scrutinee = variable "q";
                     branches =
                       [ { pattern = node (Binding "one"); guard = None; body = returning in_a_returning_branch };
                         { pattern = node Wildcard; guard = None; body = call_in "g" [ variable "d" ] } ] }));
           statement_of after_a_returning_if ])
  in
  check "every block step's result positions are returned calls"
    (List.sort_uniq compare (Faults.returned_calls every_step)
     = List.sort compare [ returned_by_the_if.id; in_a_returning_branch.id; after_a_returning_if.id ]);
  check "the raising form writes each of them as the call itself"
    (let text = Option.value ~default:"" (Translate.tail (fault_environment ()) every_step) in
     contains_text text "(f (a))" && contains_text text "(f (b))" && contains_text text "(f (c))" && not (contains_text text "or_fault ((f"));
  let bound_first = call_in "f" [ variable "e" ] in
  let bound_then_read =
    node (Block [ node (Let { pattern = node (Binding "y"); bound = bound_first }); statement_of (variable "y") ])
  in
  check "near miss: a bound call is no returned call" (Faults.returned_calls bound_then_read = []);
  (* Both branches of an if with an else, and a `return` in a loop that no
     result position carries (found by the walk over every `return`). *)
  let then_call = call_in "f" [ variable "a" ] and else_call = call_in "g" [ variable "b" ] in
  check "both branches of an if-else in a result position are returned calls"
    (List.sort_uniq compare (Faults.returned_calls (node (If { condition = variable "p"; then_branch = then_call; else_branch = Some else_call })))
     = List.sort compare [ then_call.id; else_call.id ]);
  let in_loop = call_in "f" [ variable "c" ] in
  let looping =
    node
      (Block
         [ node (While { condition = variable "p"; body = node (Block [ node (Return in_loop) ]) });
           statement_of (ok (variable "x")) ])
  in
  check "a `return f(x)` in a loop is a returned call" (Faults.returned_calls looping = [ in_loop.id ]);
  check "near miss: an if with no else gives no result position"
    (Faults.returned_calls (node (If { condition = variable "p"; then_branch = then_call; else_branch = None })) = []);
  (* The raising form's Early_return (Faults.takes_early_return): a
     `return` outside every result position, of no Err. *)
  let early returned =
    node
      (Block
         [ node
             (Let
                { pattern = node (Binding "y");
                  bound = node (If { condition = variable "p"; then_branch = returning returned; else_branch = Some (variable "z") }) });
           statement_of (ok (variable "y")) ])
  in
  let takes body = Faults.takes_early_return ~scope:() ~enter:(fun () _ -> ()) ~carries:(fun () _ -> false) body in
  check "a `return` of no Err inside a bound value takes Early_return" (takes (early (ok (variable "w"))));
  check "near miss: a `return` of an Err there raises in place" (not (takes (early (err (variable "w")))));
  check "near miss: a `return` in a result position is its value" (not (takes (returning (ok (variable "w")))));
  check "near miss: a returning if's `return` is in a result position too"
    (not
       (takes
          (node
             (Block
                [ statement_of (node (If { condition = variable "p"; then_branch = returning (ok (variable "w")); else_branch = None }));
                  statement_of (ok (variable "y")) ]))));
  (* The order proof: two operands whose `?`s may each raise Fault, f's
     body total by Totality (its Err is a value there). Roc's left one must
     win, so both are bound, left first; one alone binds nothing. *)
  let total = Totality.decide ~typed:(fun _ -> Totality.untyped) ~fragments:[] ~cut_over:[] ~definitions:[ ("M", fails) ] in
  check "f's Roc body is total (the case the order rule must still bind)" (total.total = [ ("M", "f") ]);
  let pair a b = call_in "g" [ tried (call_in "f" [ variable a ]); b ] in
  let text = Option.value ~default:"" (Translate.expression (fault_environment ~totality:total ()) (pair "a" (tried (call_in "f" [ variable "b" ])))) in
  check "two faulting operands are bound in source order: the left one's Fault wins"
    (contains_text text "let evaluated_1 = (f (a)) in\nlet evaluated_2 = (f (b)) in");
  check "near miss: one faulting operand beside a plain one binds nothing"
    (not (contains_text (Option.value ~default:"" (Translate.expression (fault_environment ~totality:total ()) (pair "a" (variable "b")))) "evaluated_"));
  (* Native ints for counts (counts.ml), each rule beside its near miss.
     Each body reads `$i + 1` on its own, beside the var's assignment, so
     the read is native only when the var is a counter. *)
  let plus_one name = node (Binary { operator = Plus; left = variable name; right = node (Integer "1") }) in
  let body_of ~variable_name ~start ~assigned read =
    node
      (Block
         [ node (Var { variable = variable_name; initial = start });
           node (Assign { variable = variable_name; assigned });
           node (Expression_statement read) ])
  in
  let counted ?(library = "U64") ?(start = node (Integer "0")) ?assigned () =
    let read = plus_one "$i" in
    let assigned = match assigned with Some a -> a | None -> plus_one "$i" in
    let t =
      Counts.decide ~library_of:(fun _ _ -> Some library)
        ~definitions:[ ("M", function_definition "f" "x" (body_of ~variable_name:"$i" ~start ~assigned read)) ]
    in
    (read, t)
  in
  let native t e = Counts.native t ~module_name:"M" e in
  let read, t = counted () in
  check "a U64 var from 0, only `+ 1`: its read `+ 1` is native"
    (native t read && t.native_counters = [ ("M.f", "$i") ]);
  let read, t = counted ~library:"I64" () in
  check "near miss: I64 too" (native t read);
  let read, t = counted ~library:"U8" () in
  check "a U8 counter keeps its checked plus (its bound is 255), and is no native counter"
    (not (native t read) && t.native_counters = [] && List.map fst t.declined = [ "M.f $i" ]);
  let read, t = counted ~start:(variable "x") () in
  check "a var that starts at a parameter keeps the checked plus"
    (not (native t read) && List.map fst t.declined = [ "M.f $i" ]);
  let read, t = counted ~start:(node (Integer "4294967296")) () in
  check "a var that starts past 2^31 keeps it" (not (native t read));
  let read, t = counted ~start:(node (Integer "2147483648")) () in
  check "near miss: a start of exactly 2^31 is a counter" (native t read);
  let read, t = counted ~assigned:(node (Binary { operator = Plus; left = variable "$i"; right = node (Integer "2") })) () in
  check "a var also assigned `+ 2` keeps it" (not (native t read));
  let read, t = counted ~assigned:(node (Binary { operator = Plus; left = variable "$i"; right = variable "x" })) () in
  check "a var also assigned `+ x` keeps it" (not (native t read));
  (* Node ids are per module: M's counter read and N's `$j + 1` (of a var
     from a parameter) share an id, and only M's is native. *)
  let read = plus_one "$i" in
  let other = { (plus_one "$j") with id = read.id } in
  let two_modules =
    Counts.decide ~library_of:(fun _ _ -> Some "U64")
      ~definitions:
        [ ("M", function_definition "f" "x" (body_of ~variable_name:"$i" ~start:(node (Integer "0")) ~assigned:(plus_one "$i") read));
          ("N", function_definition "g" "x" (body_of ~variable_name:"$j" ~start:(variable "x") ~assigned:(plus_one "$j") other)) ]
  in
  check "two modules share a node id: M's counter is native, N's other `+ 1` is not"
    (Counts.native two_modules ~module_name:"M" read && not (Counts.native two_modules ~module_name:"N" other));
  check "a count addition never raises (Totality reads native_addition)"
    (not (Totality.may_raise Totality.empty ~typed:{ Totality.untyped with native_addition = (fun _ -> true) } (plus_one "$i")));
  check "near miss: any other `+` may raise" (Totality.may_raise Totality.empty ~typed:Totality.untyped (plus_one "$i"));
  (* The reader: a module's file-level definitions, after its `.{ }`. *)
  let flat_id = ref 0 in
  let flat ?(attributes = []) kind children =
    incr flat_id;
    { Flat_tree.id = !flat_id; kind; span = None; attributes; children }
  in
  let ident raw = flat ~attributes:[ ("raw", raw) ] "e-ident" [] in
  let lambda parameter body = flat "e-lambda" [ flat "args" [ flat ~attributes:[ ("raw", parameter) ] "p-ident" [] ]; body ] in
  let decl name value = flat "s-decl" [ flat ~attributes:[ ("raw", name) ] "p-ident" []; value ] in
  let roc_file ~inside ~file_level =
    let block =
      flat "s-type-decl"
        [ flat ~attributes:[ ("name", "M") ] "header" []; flat "ty-tag-union" [ flat "tags" [] ]; flat "associated" inside ]
    in
    { Flat_tree.path = "M.roc"; root = flat "file" [ flat "type-mod" []; flat "statements" (block :: file_level) ] }
  in
  let read_module ?(source = [||]) file =
    let refusals = Refusal.collector () in
    let m = Reader.roc_module refusals ~source file in
    (m, List.map (fun (r : Refusal.t) -> r.kind) (Refusal.all refusals))
  in
  let callee_of (m : roc_module option) name =
    match m with
    | Some m -> (
      match (List.find (fun (d : definition) -> d.definition_name = name) m.definitions).definition_value.shape with
      | Lambda { body = { shape = Call { callee = { shape = Variable n; _ }; _ }; _ }; _ } -> Some n
      | _ -> None)
    | None -> None
  in
  let m, refused =
    read_module
      (roc_file
         ~inside:[ decl "f" (lambda "x" (flat "e-apply" [ ident "g"; ident "x" ])) ]
         ~file_level:[ decl "g" (lambda "y" (ident "y")) ])
  in
  check "a file-level definition is the module's, and a read of it inside the braces is qualified"
    (refused = []
    && Option.map (fun (m : roc_module) -> List.map (fun (d : definition) -> d.definition_name) m.definitions) m = Some [ "f"; "g" ]
    && callee_of m "f" = Some { qualifier = Some "M"; base = "g" });
  let m, refused =
    read_module (roc_file ~inside:[ decl "f" (lambda "x" (flat "e-apply" [ ident "g"; ident "x" ])) ] ~file_level:[])
  in
  check "near miss: with no file-level `g`, the read of `g` stays unqualified"
    (refused = [] && callee_of m "f" = Some { qualifier = None; base = "g" });
  let _, refused =
    read_module
      (roc_file
         ~inside:[ decl "f" (lambda "g" (flat "e-apply" [ ident "g"; ident "g" ])) ]
         ~file_level:[ decl "g" (lambda "y" (ident "y")) ])
  in
  check "a parameter named for a file-level definition is refused" (refused = [ Refusal.Private_name_bound "g" ]);
  (* Every binder kind the refusal guards, each beside a near miss binding
     another name; the body reads the binder's name. *)
  let p_ident raw = flat ~attributes:[ ("raw", raw) ] "p-ident" [] in
  let with_binder name =
    [ ("a match branch", flat "e-match" [ ident "x"; flat "branches" [ flat "branch" [ p_ident name; ident name ] ] ]);
      ("a `=`", flat "e-block" [ flat "statements" [ decl name (ident "x"); ident name ] ]);
      ("a `for` item",
        flat "e-block" [ flat "statements" [ flat "s-for" [ p_ident name; ident "x"; flat "e-block" [ flat "statements" [ ident name ] ] ]; ident "x" ] ]);
      ("a record pattern's field",
        flat "e-match" [ ident "x"; flat "branches" [ flat "branch" [ flat "p-record" [ flat ~attributes:[ ("name", name); ("rest", "false") ] "field" [] ]; ident name ] ] ]) ]
  in
  List.iter2
    (fun (kind, binding_g) (_, binding_h) ->
      let read body = read_module (roc_file ~inside:[ decl "f" (lambda "x" body) ] ~file_level:[ decl "g" (lambda "y" (ident "y")) ]) in
      let _, refused = read binding_g in
      check (kind ^ " binding a file-level definition's name is refused") (refused = [ Refusal.Private_name_bound "g" ]);
      let _, refused = read binding_h in
      check ("near miss: " ^ kind ^ " binding another name is read") (refused = []))
    (with_binder "g") (with_binder "h");
  (* A file-level type, named in an annotation inside the braces. *)
  let ty_named name = flat ~attributes:[ ("name", name) ] "ty" [] in
  (* `T : [A]` on line 1: the header's span ends at T, the body's starts at `[`. *)
  let at_line ~from ~until (n : Flat_tree.node) = { n with span = Some { Span.start = { line = 1; column = from }; stop = { line = 1; column = until } } } in
  let type_decl_of name ~source =
    let body_column = String.index source '[' + 1 in
    flat "s-type-decl"
      [ at_line ~from:1 ~until:(String.length name + 1) (flat ~attributes:[ ("name", name) ] "header" []);
        at_line ~from:body_column ~until:(String.length source + 1) (flat "ty-tag-union" [ flat "tags" [ ty_named "A" ] ]) ]
  in
  let m, refused =
    read_module ~source:[| "T : [A]" |]
      (roc_file
         ~inside:[ flat ~attributes:[ ("name", "f") ] "s-type-anno" [ flat "ty-fn" [ ty_named "T"; ty_named "U8" ] ]; decl "f" (lambda "x" (ident "x")) ]
         ~file_level:[ type_decl_of "T" ~source:"T : [A]" ])
  in
  let kind_read source =
    match read_module ~source:[| source |] (roc_file ~inside:[ type_decl_of "T" ~source ] ~file_level:[]) with
    | Some m, _ -> (List.hd m.type_declarations).type_kind
    | None, _ -> failwith "no module"
  in
  check "a type declared with `:` is read as an alias" (kind_read "T : [A]" = Alias);
  check "near miss: a type declared with `:=` is read as nominal" (kind_read "T := [A]" = Nominal);
  check "near miss: a type declared with `::` is read as nominal (opaque)" (kind_read "T :: [A]" = Nominal);
  check "a declaration split by neither stops the run"
    (match kind_read "T = [A]" with _ -> false | exception Tool_output.Malformed _ -> true);
  check "a file-level type named in an annotation is qualified (`M.T`), other names not"
    (refused = []
    && match m with
       | Some m -> (
         match (List.find (fun (d : definition) -> d.definition_name = "f") m.definitions).annotation with
         | Some { shape = Type_function { parameters = [ { shape = Type_name "M.T"; _ } ]; result = { shape = Type_name "U8"; _ } }; _ } -> true
         | _ -> false)
       | None -> false);
  check "a package's import (`js.Lexer`) names the module as the code qualifies it" (Reader.imported_module "js.Lexer" = "Lexer");
  check "near miss: a plain import stays as it is" (Reader.imported_module "KavaTokens" = "KavaTokens");
  let typed_int, refused = (let refusals = Refusal.collector () in
    let e = Reader.expression { Reader.refusals } (flat ~attributes:[ ("raw", "1"); ("type", "U64") ] "e-typed-int" []) in
    (e, Refusal.all refusals)) in
  check "`1.U64` is read as the integer 1" (refused = [] && typed_int.shape = Integer "1");
  (* `==` on a Try of a plain ok and bare error tags. *)
  let try_compare type_text =
    let environment = environment ~types:[ (9, type_text) ] () in
    let text = Translate.expression environment (node (Binary { operator = Equal; left = node ~line:9 (Variable { qualifier = None; base = "got" }); right = variable "wanted" })) in
    (text, kinds environment)
  in
  check "`==` on Try(U8, [OutOfBounds]) is OCaml's `=`"
    (match try_compare "Try(U8, [OutOfBounds])" with Some t, [] -> contains_text t "(got) = (wanted)" | _ -> false);
  check "near miss: an error tag with a payload is refused"
    (match try_compare "Try(U8, [Bad(Str)])" with None, [ Refusal.Operator_on_type _ ] -> true | _ -> false);
  (* A whole-number Dec's saturating step. *)
  let dec_call method_name =
    node (Method_call { receiver = node ~line:9 (Variable { qualifier = None; base = "depth" }); method_name; arguments = [ node ~line:10 (Integer "1") ] })
  in
  let dec_types = [ (9, "Dec"); (10, "Dec") ] in
  check "a Dec's minus_saturated is I64's checked minus"
    (contains_text (text_of ~types:dec_types (dec_call "minus_saturated")) "(I64.minus (depth) (");
  check "near miss: any other Dec method is refused"
    (let environment = environment ~types:dec_types () in
     ignore (Translate.expression environment (dec_call "div_trunc"));
     kinds environment = [ Refusal.Method_on_type (Checked_type.Named "Dec") ]);
  (* Tuples in types: `List((Str, U8))`. *)
  let ty name = flat ~attributes:[ ("name", name) ] "ty" [] in
  let read_type node =
    let refusals = Refusal.collector () in
    let t = Reader.type_expression { Reader.refusals } node in
    (t, Refusal.all refusals)
  in
  let pair_list, refused = read_type (flat "ty-apply" [ ty "List"; flat "ty-tuple" [ ty "Str"; ty "U8" ] ]) in
  check "a tuple in a type is read" (refused = []);
  check "a tuple type is OCaml's, parenthesized as an argument"
    (Translate.type_text (environment ()) pair_list = Some "(Rstr.t * int) Rlist.t");
  let union_pair, _ = read_type (flat "ty-tuple" [ ty "Str"; flat "ty-tag-union" [ flat "tags" [ ty "Typed"; ty "Untyped" ] ] ]) in
  check "a union written inside a tuple type is refused, by name"
    (let e = environment () in
     Translate.type_text e union_pair = None && kinds e = [ Refusal.Anonymous_type_in_tuple ]);
  let record_pair, _ = read_type (flat "ty-tuple" [ ty "Str"; flat "ty-record" [ flat ~attributes:[ ("name", "f") ] "anno-record-field" [ ty "U8" ] ] ]) in
  check "so is a record" (let e = environment () in Translate.type_text e record_pair = None && kinds e = [ Refusal.Anonymous_type_in_tuple ]);
  let _, refused = read_type (flat "ty-tuple" [ ty "Str" ]) in
  check "near miss: a one-item ty-tuple is no tuple, and stays unread" (List.length refused = 1);
  (* Roc's Can as the Roc side (can_bindings.ml), from a hand-written
     format-2 sample in the form of roc-types' FORMAT.md, "Bindings", until
     a format-2 roc-types is installed. Module M, as its spans say:
       line 3  f = |n| n        the parameter `n` at 3.6-3.7, its read at 3.9-3.10
       line 4  var $t = 1       `$t` at 4.6-4.8, in the statement 4.2-4.12
       line 5  $t = $t + 1      the statement 5.2-5.13 (its `r` record spans `$t`, 5.2-5.4, as
                                roc-types 0.1.0_RC1 writes it), its read of `$t` at 5.7-5.9
       line 6  "${n}"           a read of `n` at 6.4-6.5, and the interpolation's own binding there
       line 7  echo!            a platform value, bound at no source place (1.1-1.1) *)
  let at line column stop = { Span.start = { line; column }; stop = { line; column = stop } } in
  let sample =
    Can_bindings.of_lines ~source:"sample"
      [ "roc-types 2 0.1.0_RC1"; "== /m/M.roc"; "t\texpr\te_lookup_local\t3\t9\t3\t10\tStr"; "l\t3\t9\t3\t10\tassign\t3\t6\t3\t7";
        "l\t5\t7\t5\t9\tvar_assign\t4\t6\t4\t8"; "r\t5\t2\t5\t4\t4\t6\t4\t8"; "l\t6\t4\t6\t5\tassign\t3\t6\t3\t7";
        "l\t6\t4\t6\t5\tassign\t6\t4\t6\t5"; "l\t7\t1\t7\t6\tassign\t1\t1\t1\t1" ]
  in
  let m = match sample with Held modules -> Some (Can_bindings.for_module modules "/m/M.roc") | Absent _ -> None in
  check "a format-2 sample is held, with its module" (Option.is_some m);
  check "near miss: a format-1 output has no binding records, and says why"
    (match Can_bindings.of_lines ~source:"old" [ "roc-types 1 0.1.0_RC1"; "== /m/M.roc"; "t\texpr\te_str\t1\t1\t1\t2\tStr" ] with
     | Absent why -> String.length (Can_bindings.skipped_line why) > 0
     | Held _ -> false);
  Option.iter
    (fun m ->
      let held = { Can_bindings.bindings = m; top_level = [ ("f", at 3 1 10); ("g", at 2 1 10) ] } in
      check "Can binds the read of `n` to the parameter" (Can_bindings.binding_for m ~assignment:false (at 3 9 10) = Can_binding (at 3 6 7));
      check "an interpolation's own binding, at the read's span, is dropped"
        (Can_bindings.binding_for m ~assignment:false (at 6 4 5) = Can_binding (at 3 6 7));
      check "Can binds the assignment to `$t` to its var, joined by where the statement starts" (Can_bindings.binding_for m ~assignment:true (at 5 2 13) = Can_binding (at 4 6 8));
      check "near miss: an assignment starting elsewhere has no binding" (Can_bindings.binding_for m ~assignment:true (at 5 3 13) = Can_none);
      check "a read Can never looked up has no binding" (Can_bindings.binding_for m ~assignment:false (at 9 1 2) = Can_none);
      let answer ?(assignment = false) read_span read_name walk = { Can_bindings.read_span = Some read_span; read_name; assignment; walk } in
      check "the walk's var agrees with Can's var pattern (its name, inside the statement)"
        (Can_bindings.disagreements m ~top_level:held.top_level
           [ answer (at 5 7 9) "$t" (Walk_var { statement = Some (at 4 2 12); name = "$t" });
             answer ~assignment:true (at 5 2 13) "$t" (Walk_var { statement = Some (at 4 2 12); name = "$t" }) ]
         = []);
      check "near miss: a var of another statement disagrees"
        (List.length (Can_bindings.disagreements m ~top_level:held.top_level [ answer (at 5 7 9) "$t" (Walk_var { statement = Some (at 8 2 12); name = "$t" }) ]) = 1);
      check "a module value Can has no local lookup for, and the module doesn't define, agrees (an import's)"
        (Can_bindings.disagreements m ~top_level:held.top_level [ answer (at 9 1 2) "h" (Walk_module_value "h") ] = []);
      check "near miss: a module value the module defines, where Can has no local lookup, disagrees"
        (List.length (Can_bindings.disagreements m ~top_level:held.top_level [ answer (at 9 1 2) "g" (Walk_module_value "g") ]) = 1);
      (* Check 1 wired: Translate.definition holds the walk to Can. *)
      let spanned span kind shape =
        incr next_id;
        { id = !next_id; roc_kind = kind; span = Some span; shape }
      in
      let f_reading name =
        {
          definition_span = Some (at 3 1 10);
          definition_name = "f";
          annotation = Some (node (Type_function { parameters = [ u8 ]; result = u8 }));
          definition_value =
            spanned (at 3 5 10) "e-lambda"
              (Lambda { parameters = [ spanned (at 3 6 7) "p-ident" (Binding "n") ]; body = spanned (at 3 9 10) "e-ident" (Variable { qualifier = None; base = name }) });
        }
      in
      let differs d =
        let environment = environment ~roc_can_scopes:held () in
        ignore (Translate.definition environment d);
        List.filter (function Refusal.Walk_binding_differs _ -> true | _ -> false) (kinds environment)
      in
      check "the walk's parameter is Can's: no refusal" (differs (f_reading "n") = []);
      (* The plant: the walk resolves the read outward, to the module's `g`,
         where Roc's Can binds it to the parameter (the review's finding 3,
         a walk wrong where the emitter and the checker would agree). *)
      check "planted: a walk that binds the read to the module's `g`, where Can binds the parameter, is refused naming both"
        (match differs (f_reading "g") with
         | [ Refusal.Walk_binding_differs why ] ->
           contains_text why "the module's top-level g" && contains_text why "Roc's Can to the pattern at 3.6-3.7"
         | _ -> false))
    m;
  (* An open record pattern, `{ class, .. }`: its `..` field reads as nothing. *)
  let read_pattern node =
    let refusals = Refusal.collector () in
    let p = Reader.pattern { Reader.refusals } node in
    (p, Refusal.all refusals)
  in
  let named_field name = flat ~attributes:[ ("name", name); ("rest", "false") ] "field" [] in
  let rest_field = flat ~attributes:[ ("rest", "true") ] "field" [] in
  let opened, refused = read_pattern (flat "p-record" [ named_field "hops"; rest_field ]) in
  check "an open record pattern is read as its named fields"
    (refused = [] && match opened.shape with Record_pattern [ ("hops", { shape = Binding "hops"; _ }) ] -> true | _ -> false);
  check "and written as OCaml's open record pattern"
    (match Translate.pattern ~expected:"t" (environment ()) opened with Some text -> contains_text text "{ hops = hops; _ }" | None -> false);
  let _, refused = read_pattern (flat "p-record" [ rest_field; named_field "hops" ]) in
  check "near miss: a `..` before the last field stays unread" (List.length refused = 1);
  let _, refused = read_pattern (flat "p-record" [ rest_field ]) in
  check "near miss: `{ .. }` alone stays unread" (List.length refused = 1);
  let _, refused = read_pattern (flat "p-record" [ named_field "hops"; flat ~attributes:[ ("name", "others"); ("rest", "true") ] "field" [] ]) in
  check "near miss: a named rest (`..others`) stays unread" (List.length refused = 1);
  (* `Ok({})`: the empty record pattern is unit. *)
  let empty, refused = read_pattern (flat "p-record" []) in
  check "an empty record pattern is read as one of no field" (refused = [] && match empty.shape with Record_pattern [] -> true | _ -> false);
  check "and written as unit, with no type to name"
    (match Translate.pattern (environment ()) (node (Tag_pattern { tag = "Ok"; payloads = [ empty ] })) with Some text -> contains_text text "(())" | None -> false);
  check "near miss: a record pattern with a field and no type is refused"
    (let environment = environment () in
     ignore (Translate.pattern environment (node (Record_pattern [ ("hops", node (Binding "hops")) ])));
     kinds environment = [ Refusal.Pattern_parameter ]);
  (* `crash why` as a statement: read as the statement's expression. *)
  let crash_statement =
    let refusals = Refusal.collector () in
    (Reader.statement { Reader.refusals } (flat "s-crash" [ flat ~attributes:[ ("raw", "why") ] "e-ident" [] ]), Refusal.all refusals)
  in
  check "a crash statement is read as a crash expression's statement"
    (match crash_statement with { shape = Expression_statement { shape = Crash { shape = Variable { base = "why"; _ }; _ }; _ }; _ }, [] -> true | _ -> false);
  check "near miss: a statement of no rule stays unread"
    (let refusals = Refusal.collector () in
     ignore (Reader.statement { Reader.refusals } (flat "s-dbg" []));
     List.length (Refusal.all refusals) = 1);
  (* List patterns (translate.ml's match_patterns): a match of list patterns
     and `_` matches the items as an OCaml list. *)
  let arm pattern body = { pattern; guard = None; body } in
  let none_text = node (String_literal [ Text "none" ]) in
  let list_match arms = node (Match { scrutinee = variable "parts"; branches = arms }) in
  let one_word = node (List_pattern [ node (Binding "word") ]) in
  let word_length = node (List_pattern [ node (Binding "word"); node (String_pattern "length") ]) in
  let matched = text_of (list_match [ arm one_word (variable "word"); arm word_length (variable "word"); arm (node Wildcard) none_text ]) in
  check "a match of list patterns matches the first items, one past the longest pattern, as an OCaml list"
    (contains_text matched "(match (Rlist.first_items parts 3) with" && contains_text matched "| [word] ->"
    && contains_text matched "| [word; \"length\"] ->" && contains_text matched "| _ ->");
  check "near miss: a match of no list pattern matches the value itself"
    (let plain = text_of (list_match [ arm (node (Binding "word")) (variable "word") ]) in
     contains_text plain "(match parts with" && not (contains_text plain "Rlist.first_items"));
  check "near miss: a list pattern beside a binding is refused"
    (refused_by (list_match [ arm one_word (variable "word"); arm (node (Binding "rest")) none_text ]) = [ Refusal.List_pattern_place ]);
  check "near miss: a list pattern inside a tag's is refused"
    (refused_by (list_match [ arm (node (Tag_pattern { tag = "Ok"; payloads = [ one_word ] })) (variable "word"); arm (node Wildcard) none_text ])
    = [ Refusal.List_pattern_place ]);
  let rest_read, refused = read_pattern (flat "p-list" [ flat ~attributes:[ ("raw", "a") ] "p-ident" []; flat "p-list-rest" [] ]) in
  check "near miss: a list pattern with a `..` rest stays unread"
    (List.length refused = 1 && match rest_read.shape with Unread_pattern _ -> true | _ -> false);
  (* A `return` in a lambda: the lambda's own Early_return, of its result type. *)
  let returning_lambda = node ~line:7 (Lambda { parameters = [ node (Binding "y") ]; body = node (Return_expression (variable "y")) }) in
  let lambda_environment = environment ~types:[ (7, "U64 -> U64") ] () in
  let lambda_text = Translate.expression lambda_environment returning_lambda in
  check "a lambda with a `return` gets its own Early_return, of its result type"
    (match lambda_text with
     | Some t -> contains_text t "let exception Early_return of int in" && contains_text t "raise (Early_return (y))" && contains_text t "with Early_return value -> value"
     | None -> false);
  check "and the enclosing definition's handler state is put back" (not lambda_environment.current_definition.has_return);
  check "near miss: one with no checked type is refused, its return having no type"
    (refused_by (node (Lambda { parameters = [ node (Binding "y") ]; body = node (Return_expression (variable "y")) })) = [ Refusal.Lambda_result_untyped ]);
  check "near miss: a lambda with no return has no handler"
    (match Translate.expression (environment ~types:[ (7, "U64 -> U64") ] ()) (node ~line:7 (Lambda { parameters = [ node (Binding "y") ]; body = variable "y" })) with
     | Some t -> not (contains_text t "Early_return")
     | None -> false);
  (* A `return` in a let's value (`v = match x { _ => return x }`): the
     function's exception form, since no result position carries it. *)
  let value_return result_position =
    let matched = node (Match { scrutinee = variable "x"; branches = [ { pattern = node Wildcard; guard = None; body = node (Return_expression (variable "x")) } ] }) in
    let body =
      if result_position then matched
      else node (Block [ node (Let { pattern = node (Binding "v"); bound = matched }); node (Expression_statement (variable "v")) ])
    in
    match Translate.definition (environment ()) (function_definition "f" "x" body) with Some (_, text) -> text | None -> "refused"
  in
  check "a return in a let's value takes the function's Early_return" (contains_text (value_return false) "let exception Early_return of");
  check "near miss: one in the result position is its value, with no exception" (let t = value_return true in t <> "refused" && not (contains_text t "Early_return"));
  (* A `?` in a lambda (`|x| f(x)?`): it raises the lambda's own
     Early_return, never the enclosing function's. *)
  let position_of ?(from = 0) haystack needle =
    let n = String.length needle in
    let rec at i = if i + n > String.length haystack then None else if String.sub haystack i n = needle then Some i else at (i + 1) in
    at from
  in
  let occurrences haystack needle =
    let n = String.length needle in
    let rec at i count = if i + n > String.length haystack then count else at (i + 1) (if String.sub haystack i n = needle then count + 1 else count) in
    at 0 0
  in
  (* Whether the lambda's `raise (Early_return (Error` sits between its own
     `let exception` and its own `with Early_return`. *)
  let raises_its_own text =
    match position_of text "(fun x ->\nlet exception Early_return of" with
    | None -> false
    | Some handler -> (
      match (position_of ~from:handler text "raise (Early_return (Error", position_of ~from:handler text "with Early_return") with
      | Some raised, Some handled -> raised < handled
      | _ -> false)
  in
  let f_of_x = node (Call { callee = variable "f"; arguments = [ variable "x" ] }) in
  let trying_lambda tried = node ~line:8 (Lambda { parameters = [ node (Binding "x") ]; body = (if tried then node (Try_or_return f_of_x) else f_of_x) }) in
  let lambda_types = [ (8, "U64 -> Try(U64, Str)") ] in
  let tried_text = text_of ~types:lambda_types (trying_lambda true) in
  check "a `?` in a lambda raises the lambda's own Early_return, inside its `let exception`" (raises_its_own tried_text);
  check "near miss: a lambda of no `?` has no handler"
    (let t = text_of ~types:lambda_types (trying_lambda false) in t <> "" && not (contains_text t "Early_return"));
  (* The same lambda inside a function with its own Early_return (a
     `return` in a let's value): two handlers, the lambda's innermost. *)
  let in_returning_function tried =
    let matched = node (Match { scrutinee = variable "x"; branches = [ { pattern = node Wildcard; guard = None; body = node (Return_expression (variable "x")) } ] }) in
    let body =
      node
        (Block
           [ node (Let { pattern = node (Binding "v"); bound = matched });
             node (Let { pattern = node (Binding "h"); bound = trying_lambda tried });
             node (Expression_statement (node (Call { callee = variable "h"; arguments = [ variable "v" ] }))) ])
    in
    match Translate.definition (environment ~types:lambda_types ()) (function_definition "g" "x" body) with Some (_, text) -> text | None -> "refused"
  in
  let nested = in_returning_function true in
  check "a lambda's `?` inside a function with its own Early_return raises the innermost handler, the lambda's"
    (occurrences nested "let exception Early_return of" = 2 && raises_its_own nested);
  check "near miss: with no `?` in the lambda, the function's is the one handler"
    (let t = in_returning_function false in t <> "refused" && occurrences t "let exception Early_return of" = 1);
  (* Roc's `=>`, a function with effects (`Canvas.Host, Bytecode.Program,
     Vm.Settings => Vm.Outcome`), reads as `->` does: one OCaml function type. *)
  let host = Checked_type.Named "Canvas.Host" in
  let outcome = Checked_type.Named "Vm.Outcome" in
  check "`=>` reads as a function, its parameters the comma list before it"
    (Checked_type.parse "Canvas.Host, Bytecode.Program => Vm.Outcome"
     = Checked_type.Function { parameters = [ host; Checked_type.Named "Bytecode.Program" ]; result = outcome });
  check "`=>` reads as a function inside a record field, as `->` does"
    (Checked_type.parse "{ emit!: Str => {} }"
     = Checked_type.parse "{ emit!: Str -> {} }");
  check "near miss: `=` alone is no arrow, so a comma list before it stops the parse"
    (match Checked_type.parse "Canvas.Host, Vm.Outcome = Vm.Outcome" with _ -> false | exception Checked_type.Unparsed _ -> true);
  (* A type declared outside the module's nominal block prints unqualified
     (Vm.roc's `ArrayCall`, `Walk`): qualified with its module, inside any type. *)
  let qualified = Checked_type.qualified_own ~module_name:"Vm" ~own:[ "ArrayCall"; "Walk"; "Settings" ] in
  check "a type the module declares, printed bare, is qualified, inside functions and lists too"
    (qualified (Checked_type.parse "Machine.Machine, ArrayCall, List(Walk) => Machine.Machine")
     = Checked_type.parse "Machine.Machine, Vm.ArrayCall, List(Vm.Walk) => Machine.Machine");
  check "near miss: a bare name the module doesn't declare (a builtin) and a qualified one are left"
    (qualified (Checked_type.parse "{ a: U64, b: Vm.Settings, c: Machine.Walk }")
     = Checked_type.parse "{ a: U64, b: Vm.Settings, c: Machine.Walk }");
  (* error_hint: a matched call's error union from the run's annotations,
     where the checker names none and two unions the module sees share the
     tag (Inspect.line_of_error, Canvas.effect_of_error). *)
  let hinted_environment () =
    {
      (environment ()) with
      declared_unions = [ ("N.Problem", [ "Unsupported" ]); ("O.Other", [ "Unsupported" ]) ];
      result_annotations = [ (("N", "f"), node (Type_apply { constructor = "Try"; arguments = [ u8; node (Type_name "Problem") ] })) ];
    }
  in
  let matched_call callee =
    node
      (Match
         {
           scrutinee = node (Call { callee = node (Variable { qualifier = Some "N"; base = callee }); arguments = [] });
           branches =
             [
               { pattern = node (Tag_pattern { tag = "Err"; payloads = [ node (Tag_pattern { tag = "Unsupported"; payloads = [ node (Binding "why") ] }) ] }); guard = None; body = variable "why" };
               { pattern = node Wildcard; guard = None; body = node (String_literal [ Text "fine" ]) };
             ];
         })
  in
  let hinted callee = Option.value (Translate.expression (hinted_environment ()) (matched_call callee)) ~default:"(refused)" in
  check "a matched call's Err tag takes the union its annotation's Try names, qualified"
    (contains_text (hinted "f") "| Error (N.Unsupported (why)) ->");
  check "near miss: a call with no annotation leaves the tag as the checker gives it, unqualified"
    (contains_text (hinted "g") "| Error (Unsupported (why)) ->");
  (* value_alias: a destructuring let's value names the record its pattern
     doesn't (`{ machine, values } = CollectionRules.iterated(...)`). *)
  let destructured ~typed =
    let environment = { (environment ~types:[ (41, "M.Pair") ] ()) with record_aliases = [ ("Pair", [ "machine"; "values" ]) ] } in
    let bound = node ?line:(if typed then Some 41 else None) (Call { callee = variable "paired"; arguments = [] }) in
    let s = node (Let { pattern = node (Record_pattern [ ("machine", node (Binding "machine")) ]); bound }) in
    let written = Translate.statement environment s in
    (written, kinds environment)
  in
  check "a record pattern of no checked type takes the record its let's value is"
    (match destructured ~typed:true with Some t, [] -> contains_text t "({ machine = machine; _ } : pair)" | _ -> false);
  check "near miss: with no type for the value either, the pattern is refused"
    (match destructured ~typed:false with None, [ Refusal.Pattern_parameter ] -> true | _ -> false);
  (* Payload-record aliasing (payload_records.ml): a record the transpiler
     named (named_for) of a new payload record's fields and types is an
     alias of it (Instructions.boxed_updated_argument and Bytecode's
     UpdateBoxed payload). *)
  let twin_record ?(named_for = Some "g") ?(field_type = u8) name =
    { type_declaration_span = None; named_for; type_kind = Alias; type_name = name; type_parameters = [];
      definition = node (Type_record [ { field_name = "items"; field_type } ]) }
  in
  let aliased_twins twins =
    let m = module_with "A" (binding_union :: twins) in
    let index =
      Checked_types.index
        [ { Checked_types.category = Checked_types.Pattern; tag = "test"; span = Some { Span.start = { line = 50; column = 1 }; stop = { line = 50; column = 2 } };
            type_text = "A.Binding" } ]
    in
    let user = { definition_span = None; definition_name = "f"; annotation = None;
                 definition_value = node (Lambda { parameters = [ node ~line:50 (Tag_pattern { tag = "Patterned"; payloads = [ node (Binding "p") ] }) ]; body = variable "x" }) } in
    let modules, _ = Payload_records.name (Names.of_renames (Hashtbl.create 1)) ~cut_over:[] ~seen_by:(fun m -> [ m ]) ~declared:(Equality.declared_types [ m ]) [ (m, index, [ user ]) ] in
    List.concat_map (fun (m : roc_module) -> List.map (fun (d : type_declaration) -> (d.type_name, d.definition.shape)) m.type_declarations) modules
  in
  let twins = aliased_twins [ twin_record "Twin"; twin_record ~named_for:None "Own"; twin_record ~field_type:(node (Type_name "Str")) "Other" ] in
  let shape_of name = List.assoc name twins in
  check "a named record of a new payload record's fields and types is an alias of it"
    (match (shape_of "binding_patterned", shape_of "Twin") with Type_record _, Type_name "A.binding_patterned" -> true | _ -> false);
  check "near miss: a record the module declares itself (no named_for) stays a record"
    (match shape_of "Own" with Type_record _ -> true | _ -> false);
  check "near miss: a named record whose field types differ stays a record"
    (match shape_of "Other" with Type_record _ -> true | _ -> false);
  (* The closed-lambda rule (generalized_lambdas.ml): a lambda Roc gave a
     closed type whose body's nodes it left open (Vm.array_sort!'s
     is_undefined) has its body typed from its own type. *)
  let closed_retyped binder_type =
    let index = lambda_index ((1, Checked_types.Pattern, binder_type) :: List.tl (open_types [])) in
    let refusals = Refusal.collector () in
    Generalized_lambdas.retype ~index ~declared:(Equality.declared_types [ use_module ]) refusals
      [ { definition_span = None; definition_name = "f"; annotation = None; definition_value = generalized_block ~reads:[] } ];
    (index, Refusal.all refusals)
  in
  let index, refused = closed_retyped "S.Use -> Bool" in
  check "a closed lambda's open body is typed from its own type"
    (refused = [] && Checked_types.expression_type index (line_span 5) = Some (Checked_type.Named "S.Role")
     && Checked_types.expression_type index (line_span 6) = Some (Checked_type.Named "S.Role"));
  let index, refused = closed_retyped "S.Use, S.Use -> Bool" in
  check "near miss: a closed type of another parameter count types nothing"
    (refused = [] && Generalized_lambdas.is_generalized (Option.get (Checked_types.expression_type index (line_span 6))));
  (* quadratic-string-build: a Str.concat whose first operand was taken out
     of its list by List.replace (`taken.prev`), which Roc grows in place:
     bound by the match's pattern (Instructions.local_appended), or the name
     a let gives that match (template_joined's `so_far`). *)
  let concat_of first = node (Call { callee = node (Variable { qualifier = Some "Str"; base = "concat" }); arguments = [ first; variable "tail" ] }) in
  let taken_out ~field ~read_binds =
    (* `match taken.<field> { Text(text) => <body> }`; [read_binds] says
       whether the read of `text` resolves to the pattern's binder. *)
    let binder = node (Binding "text") in
    let read = variable "text" in
    let environment = environment ~types:[ (61, "{ list: List(Str), prev: Str }") ] () in
    if read_binds then environment.current_definition.roc_reads <- [ ((read.id, "text"), Some binder.id) ];
    let scrutinee = node (Field_access { record = node ~line:61 (Variable { qualifier = None; base = "taken" }); field }) in
    (environment, node (Match { scrutinee; branches = [ { pattern = node (Tag_pattern { tag = "Text"; payloads = [ binder ] }); guard = None; body = concat_of read } ] }), binder, read)
  in
  let marked (environment, e) = match Translate.expression environment e with Some t -> contains_text t "quadratic-string-build" | None -> false in
  let environment, matched, _, _ = taken_out ~field:"prev" ~read_binds:true in
  check "a Str.concat of a value a match on List.replace's prev binds is marked" (marked (environment, matched));
  let environment, matched, _, _ = taken_out ~field:"list" ~read_binds:true in
  check "near miss: a match on another field of the record marks nothing" (not (marked (environment, matched)));
  let environment, matched, _, _ = taken_out ~field:"prev" ~read_binds:false in
  check "near miss: a read that is not the pattern's binder (spelled the same) marks nothing" (not (marked (environment, matched)));
  (* template_joined: `so_far = match taken.prev { Text(text) => text }`, then `Str.concat(Str.concat(so_far, phrase), piece)`. *)
  let let_bound ~read_binds =
    let environment, _, binder, read = taken_out ~field:"prev" ~read_binds:false in
    let matched = node (Match { scrutinee = node (Field_access { record = node ~line:61 (Variable { qualifier = None; base = "taken" }); field = "prev" }); branches = [ { pattern = node (Tag_pattern { tag = "Text"; payloads = [ binder ] }); guard = None; body = read } ] }) in
    let so_far = node (Binding "so_far") in
    let so_far_read = variable "so_far" in
    environment.current_definition.roc_reads <- ((read.id, "text"), Some binder.id) :: (if read_binds then [ ((so_far_read.id, "so_far"), Some so_far.id) ] else []);
    let block = node (Block [ node (Let { pattern = so_far; bound = matched }); node (Expression_statement (concat_of (concat_of so_far_read))) ]) in
    (environment, block)
  in
  check "a Str.concat of the name a let gives such a match is marked" (marked (let_bound ~read_binds:true));
  check "near miss: a `so_far` read bound elsewhere marks nothing" (not (marked (let_bound ~read_binds:false)));
  (* Roc's `!`: a value's spelled `_effect` (Vm.roc's `key! = host.key!` beside a `key`), a type's dropped. *)
  let bang_names = Names.of_renames (Hashtbl.create 1) in
  check "a value's `!` is spelled `_effect`, wherever it falls" (Names.value bang_names "run!" = ("run_effect", false) && Names.value bang_names "key!" = ("key_effect", false));
  check "near miss: a value with no `!` keeps its name, so `key` and `key!` stay apart" (Names.value bang_names "key" = ("key", false));
  check "a type named for an effectful function drops its `!`" (Names.type_name bang_names "SpreadCalled!Argument" = Names.type_name bang_names "SpreadCalledArgument");
  check "near miss: a type with no `!` is snake-cased alone" (Names.type_name bang_names "SpreadCalledArgument" = "spread_called_argument");
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
