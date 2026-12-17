(* Hand-written. The `kava-reader 1` oracle's printer, on the hand reader
   (middle/kava_reader.ml): a program's reader facts, or its refusal, in the
   grammar oracles/roc/ReaderLines.roc's header gives. This is the one
   place the hand types are bent back into the Roc's text: a missing name
   prints as "", a fact keyed by offset prints its token's index, a line
   and a column come from the token, `contracts` prints `Proved` (the hand
   reader reads that mode alone), and an uninitialized field prints the
   Roc's empty stretch at the token after its type. *)

open Middle

let quoted text =
  let out = Buffer.create (String.length text + 2) in
  Buffer.add_char out '"';
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string out "\\\\"
      | '"' -> Buffer.add_string out "\\\""
      | '\n' -> Buffer.add_string out "\\n"
      | '\t' -> Buffer.add_string out "\\t"
      | '\r' -> Buffer.add_string out "\\r"
      | c when Char.code c < 0x20 || Char.code c = 0x7f -> Buffer.add_string out (Printf.sprintf "\\x%02X" (Char.code c))
      | c -> Buffer.add_char out c)
    text;
  Buffer.add_char out '"';
  Buffer.contents out

let record fields = "{" ^ String.concat ", " (Long_lists.map (fun (name, value) -> name ^ "=" ^ value) fields) ^ "}"
let listed items = "[" ^ String.concat ", " items ^ "]"
let tagged name payloads = name ^ "(" ^ String.concat ", " payloads ^ ")"
let bool_text (value : bool) = if value then "true" else "false"
let int_text = string_of_int
let index_text (index : Tokens.index) = string_of_int (index :> int)
let name_text = function Some name -> quoted name | None -> quoted ""

(* The token at a byte offset a fact is keyed by, as its index. *)
let offset_index_text tokens offset =
  match Tokens.index_at_offset tokens offset with
  | Some index -> index_text index
  | None -> invalid_arg (Printf.sprintf "reader_lines: no token starts at byte %d" offset)

let rec shape_text (shape : Kava_types.shape) =
  match shape with
  | Number -> "number"
  | Whole I32 -> "i32"
  | Whole I64 -> "i64"
  | Text -> "string"
  | Boolean -> "boolean"
  | Big -> "bigint"
  | Array_of item -> tagged "Items" [ shape_text item ]
  | Record fields -> tagged "Record" [ listed (Long_lists.map (fun (name, field) -> "(" ^ quoted name ^ ", " ^ shape_text field ^ ")") fields) ]
  | Instance name -> tagged "Instance" [ quoted name ]
  | Map_of (key, value) -> tagged "Keyed" [ shape_text key; shape_text value ]
  | Set_of item -> tagged "Members" [ shape_text item ]
  | Union union ->
    let variant (v : Kava_types.variant) =
      "(" ^ quoted v.tag ^ ", " ^ listed (Long_lists.map (fun (name, field) -> "(" ^ quoted name ^ ", " ^ shape_text field ^ ")") v.payload) ^ ")"
    in
    tagged "Union" [ quoted union.name; listed (Long_lists.map variant union.variants) ]

let edit_text (edit : Edits.edit) =
  match edit with
  | Insert { at; text } -> record [ ("start", int_text at); ("end", int_text at); ("text", quoted text) ]
  | Replace { span; text } -> record [ ("start", int_text span.start); ("end", int_text span.stop); ("text", quoted text) ]

let span_text (span : Edits.span) = record [ ("start", int_text span.start); ("end", int_text span.stop); ("text", quoted "") ]
let stretch_text (stretch : Reader_facts.stretch) = record [ ("first", index_text stretch.first); ("past", index_text stretch.past) ]

let role_text (role : Reader_facts.role) =
  match role with
  | Read -> "Read"
  | Assigned -> "Assigned"
  | Updated -> "Updated"
  | Bound -> "Bound"
  | Field -> "Field"
  | Field_written -> "FieldWritten"
  | Shorthand -> "Shorthand"
  | Handed -> "Handed"

let code_text (code : Reader_facts.code) = match code with Ordinary -> "Ordinary" | Ghostly -> "Ghostly" | Clausal -> "Clausal"

let hold_text (hold : Kava_types.hold) = match hold with Shared -> "Shared" | Owned -> "Owned" | Lent -> "Lent" | In_out -> "InOut"

let typed_text (shape : Check_texts.parameter_type) =
  match shape with Typed typed -> tagged "Typed" [ shape_text typed.shape; quoted typed.written ] | Untyped -> "Untyped"

let parameter_name_text (name : Check_texts.parameter_name) = match name with Named name -> quoted name | Patterned -> quoted ""

let checks_parameter_text (parameter : Check_texts.parameter) =
  record
    [ ("name", match parameter.name with Named name -> tagged "Named" [ quoted name ] | Patterned -> "Patterned");
      ("shape", typed_text parameter.shape); ("hold", hold_text parameter.hold); ("rest", bool_text parameter.rest);
      ("line", int_text parameter.line); ("index", index_text parameter.index) ]

let atom_text (atom : Claim_sizes.atom) =
  record [ ("root", quoted atom.root); ("measure", match atom.measure with Value -> "Value" | Length -> "Length") ]

let claim_size_text (size : Claim_sizes.claim_size) =
  let term_text (term : Claim_sizes.term) =
    match term with
    | Plain atom -> tagged "Plain" [ atom_text atom ]
    | Difference { larger; smaller } -> tagged "Difference" [ record [ ("larger", atom_text larger); ("smaller", quoted smaller) ] ]
  in
  record [ ("text", quoted size.text); ("terms", listed (Long_lists.map term_text size.terms)) ]

let sized_class_text (sized_class : Reader_facts.sized_class) =
  match sized_class with
  | Logarithmic -> "Logarithmic"
  | Linear -> "Linear"
  | Linearithmic -> "Linearithmic"
  | Quadratic -> "Quadratic"
  | Cubic -> "Cubic"

let function_kind_text (kind : Reader_facts.function_kind) =
  match kind with Function -> "Function" | Method -> "Method" | Constructor -> "Constructor" | Arrow -> "Arrow"

let facts_lines (facts : Reader_facts.t) =
  let tokens = facts.tokens in
  let position index = (Tokens.get tokens index).position in
  let out = Buffer.create 4096 in
  let section field items =
    Buffer.add_string out (Printf.sprintf "%s\t%d\n" field (List.length items));
    List.iteri (fun i item -> Buffer.add_string out (Printf.sprintf "%s\t%d\t%s\n" field i item)) items
  in
  Buffer.add_string out ("file\t" ^ quoted facts.file ^ "\n");
  section "strip_edits" (Long_lists.map span_text facts.strip_cuts);
  section "checked_edits" (Long_lists.map edit_text facts.checked_edits);
  section "body_wraps"
    (Long_lists.map (fun (wrap : Reader_facts.body_wrap) -> record [ ("opened", edit_text wrap.opened); ("ended", edit_text wrap.ended) ]) facts.body_wraps);
  section "uses"
    (Long_lists.map
       (fun (met : Reader_facts.use) ->
         let at = position met.index in
         record
           [ ("name", quoted met.name); ("index", index_text met.index); ("line", int_text at.line); ("column", int_text at.column);
             ("role", role_text met.role); ("code", code_text met.code) ])
       facts.uses);
  section "constants" (Long_lists.map index_text facts.constants);
  section "ghost_names" (Long_lists.map quoted facts.ghost_names);
  section "ghost_fields" (Long_lists.map quoted facts.ghost_fields);
  section "loops" (Long_lists.map stretch_text facts.loops);
  section "bodies" (Long_lists.map stretch_text facts.bodies);
  section "loop_bodies"
    (Long_lists.map
       (fun (body : Reader_facts.loop_body) ->
         record [ ("line", int_text (position body.keyword).line); ("first", index_text body.body.first); ("past", index_text body.body.past) ])
       facts.loop_bodies);
  section "sites"
    (Long_lists.map
       (fun (site : Reader_facts.charged_site) ->
         let kind =
           match site.charge with
           | Called name -> tagged "Called" [ quoted name ]
           | Spread -> "Spread"
           | Grown name -> tagged "Grown" [ quoted name ]
           | Grown_by name -> tagged "GrownBy" [ quoted name ]
         in
         record [ ("index", index_text site.index); ("kind", kind) ])
       facts.sites);
  section "cost_claims"
    (Long_lists.map
       (fun (costed : Reader_facts.costed) ->
         let claim = costed.claim in
         let over =
           match claim.over with
           | Constant -> "Constant"
           | Over { sized_class; size } -> tagged "Over" [ record [ ("class", sized_class_text sized_class); ("size", claim_size_text size) ] ]
         in
         let at = position claim.cost_word in
         let body =
           match costed.body with
           | Framed { open_offset; close_offset } -> tagged "Framed" [ record [ ("open", int_text open_offset); ("close", int_text close_offset) ] ]
           | Unframed -> "Unframed"
         in
         record
           [ ("name", name_text costed.function_name);
             ("claim", record [ ("over", over); ("token", index_text claim.cost_word); ("line", int_text at.line); ("column", int_text at.column) ]);
             ("body", body); ("kind", function_kind_text costed.kind); ("parameters", listed (Long_lists.map checks_parameter_text costed.parameters));
             ("result_said", bool_text costed.is_result_said); ("bound_to", name_text costed.binding_name) ])
       facts.cost_claims);
  section "loop_claims" (Long_lists.map (fun word -> int_text (position word).line) facts.loop_claim_words);
  section "sizes" (Long_lists.map quoted facts.sized_functions);
  section "functions"
    (Long_lists.map
       (fun (declared : Reader_facts.declared_function) ->
         record [ ("name", quoted declared.name); ("first", index_text declared.body.first); ("past", index_text declared.body.past) ])
       facts.declared_functions);
  section "bodies_typed"
    (Long_lists.map
       (fun (body : Reader_facts.typed_body) ->
         record [ ("first", index_text body.body.first); ("past", index_text body.body.past); ("typed", bool_text body.is_typed) ])
       facts.bodies_typed);
  section "edge_guards"
    (Long_lists.map
       (fun (guarded : Reader_facts.edge_guarded) ->
         let guard (each : Check_texts.edge_guard) =
           record [ ("position", int_text each.argument_index); ("test", quoted (Check_texts.edge_guard_test each)); ("what", quoted each.what); ("line", int_text each.line) ]
         in
         record [ ("name", quoted guarded.function_name); ("guards", listed (Long_lists.map guard guarded.guards)) ])
       facts.edge_guards);
  section "owned_declared"
    (Long_lists.map
       (fun (owned : Reader_facts.owned_declaration) ->
         record [ ("index", offset_index_text tokens owned.name_offset); ("fixed", bool_text owned.is_fixed) ])
       facts.owned_declared);
  section "parameter_holds"
    (Long_lists.map
       (fun (holds : Reader_facts.parameter_holds) ->
         let each (held : Reader_facts.parameter_hold) = record [ ("name", parameter_name_text held.parameter); ("hold", hold_text held.hold) ] in
         record [ ("site", offset_index_text tokens holds.function_offset); ("holds", listed (Long_lists.map each holds.holds)) ])
       facts.parameter_holds);
  section "argument_holds"
    (Long_lists.map
       (fun (held : Reader_facts.argument_hold) -> record [ ("index", offset_index_text tokens held.argument_offset); ("hold", hold_text held.hold) ])
       facts.argument_holds);
  section "drafted"
    (Long_lists.map
       (fun (draft : Reader_facts.draft) -> record [ ("what", quoted (Reader_facts.drafted_text draft.addition)); ("index", index_text draft.index) ])
       facts.drafted);
  Buffer.add_string out "contracts\tProved\n";
  section "contracted_functions"
    (Long_lists.map
       (fun (contracted : Reader_facts.contracted) ->
         let parameter (each : Reader_facts.contracted_parameter) = record [ ("name", parameter_name_text each.name); ("shape", typed_text each.shape) ] in
         let clause (each : Reader_facts.proved_clause) =
           record [ ("word", match each.word with Requires -> "Requires" | Ensures -> "Ensures"); ("text", quoted each.text); ("at", index_text each.word_index) ]
         in
         record
           [ ("site", offset_index_text tokens contracted.function_offset); ("name", name_text contracted.function_name);
             ("parameters", listed (Long_lists.map parameter contracted.parameters)); ("clauses", listed (Long_lists.map clause contracted.clauses)) ])
       facts.contracted_functions);
  section "typed_names"
    (Long_lists.map
       (fun (named : Reader_facts.typed_name) ->
         record [ ("index", offset_index_text tokens named.name_offset); ("shape", shape_text named.shape); ("text", quoted named.written) ])
       facts.typed_names);
  section "signatures"
    (Long_lists.map
       (fun (signature : Reader_facts.signature) ->
         let parameter (each : Reader_facts.signed_parameter) =
           record [ ("name", parameter_name_text each.name); ("shape", typed_text each.shape); ("rest", bool_text each.is_rest) ]
         in
         let result =
           match signature.result with
           | Typed_result typed -> tagged "Typed" [ shape_text typed.shape; quoted typed.written ]
           | Void_result -> "Void"
           | Untyped_result -> "Untyped"
         in
         record
           [ ("site", offset_index_text tokens signature.function_offset); ("parameters", listed (Long_lists.map parameter signature.parameters));
             ("result", result) ])
       facts.signatures);
  section "typed_parameters"
    (Long_lists.map
       (fun (typed : Reader_facts.typed_parameter) -> record [ ("index", offset_index_text tokens typed.name_offset); ("shape", shape_text typed.shape) ])
       facts.typed_parameters);
  section "typed_fields"
    (Long_lists.map
       (fun (field : Reader_facts.typed_field) ->
         let value =
           match field.value with
           | Initialized stretch -> stretch_text stretch
           | Uninitialized { type_past } -> stretch_text { first = type_past; past = type_past }
         in
         record
           [ ("class_name", name_text field.class_name); ("index", index_text field.name_index); ("shape", shape_text field.shape);
             ("initializer", value) ])
       facts.typed_fields);
  section "tree_cuts"
    (Long_lists.map
       (fun (cut : Reader_facts.tree_cut) -> record [ ("start", int_text cut.start); ("end", int_text cut.stop); ("text", quoted "") ])
       facts.tree_cuts);
  section "expects"
    (Long_lists.map
       (fun (expected : Reader_facts.expected) ->
         let span = Reader_facts.expect_span facts expected in
         let first = position expected.keyword and semicolon = position expected.semicolon in
         let place line column = record [ ("line", int_text line); ("column", int_text column) ] in
         record
           [ ("keyword", index_text expected.keyword); ("past", index_text (Tokens.next expected.semicolon));
             ( "span",
               record
                 [ ("start", int_text span.start); ("end", int_text span.stop); ("first", place first.line first.column);
                   ("past", place semicolon.line (semicolon.column + 1)) ] ) ])
       facts.expects);
  Buffer.contents out

(* The `kava-reader 1` oracle of the program [text] from [file]. *)
let lines ~file text =
  let body =
    match Kava_reader.read ~file text with
    | Ok facts -> facts_lines facts
    | Error refusal ->
      let step = match refusal.rule with Tokens -> "tokens" | _ -> "reader" in
      Printf.sprintf "refused\t%s\t%d\t%d\t%s\n" step refusal.position.line refusal.position.column refusal.why
  in
  "kava-reader 1\n" ^ body
