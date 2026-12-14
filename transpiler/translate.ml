(* Roc's shapes to OCaml text, rule by rule. A construct with no rule is
   refused, with what it needs. A construct is refused for its own missing
   rule only: one whose part was refused gives no text ([None]) and no
   second refusal, so each refusal in the report is one rule to write.
   Suspicion markers (port/suspicion.txt) go on the line above what they
   mark. *)

open Syntax
open Refusal
open Checked_type

(* How a `var $x` translates when it needs no `ref` (docs/PLAN.md), along
   the block that declares it: [Shadowing] when every assignment is a
   statement of that block (successive `let x = ... in`); [Fold] when the
   others are statements of `for` bodies in that block, each loop then an
   `Rlist.fold_left` from the current value. Reads see the current value. *)
type var_mode = Shadowing | Fold | Reference  (** [Reference]: a `ref`, as ever *)

(* What the translation of one definition keeps: reset to
   `fresh_definition_state` at the start of every definition (`definition`),
   so nothing carries from one definition to the next. *)
(* A var the walk's Roc scoping has at a loop statement: its binding's
   node, and its version (the node that gave it its value: its `var`
   statement, an assignment, a loop's body or a fold's `for`) before the
   loop and at the end of the loop's body. *)
type loop_var = { var_binding : int; version_before : int; version_at_body_end : int }

type definition_state = {
  mutable has_return : bool;  (** whether the function being translated has its Return exception *)
  mutable in_raising_form : bool;
      (** whether the function is written in the raising form (faults.ml): its `?`s in place, its result positions' Err raised as Fault *)
  mutable var_modes : (string * var_mode) list;
      (** the function's `var`s that need no `ref`, by their Roc name (`$lines`) *)
  mutable try_names : (int * string) list;
      (** each `?` hoisted into a `let*`, by its node, with the name its value is bound to *)
  mutable parameter_types : (string * Checked_type.t) list;
      (** unannotated lambdas' parameters, typed from where each lambda is used *)
  mutable var_renames : (string * string) list;
      (** the function's `var`s renamed by their type (names.txt `ParserBasics.State:$onward state`) *)
  mutable annotation_types : string list;  (** the qualified type names the current function's annotation mentions *)
  mutable loop_count : int;  (** the loops made local functions so far in the function, for their names *)
  mutable ocaml_spellings : string list;
      (** the OCaml spelling of every value name the definition being translated reads or binds (`name_resolution`), which a generated name never takes (`generated_name`) *)
  mutable roc_reads : ((int * string) * int option) list;
      (** each read of a name in the definition (a variable's node, or an assignment's statement, with the Roc name) with the node id of the binding the walk's Roc scoping resolves it to; none for a module-level name (`name_resolution`) *)
  mutable var_versions : ((int * string) * int) list;
      (** each read of a var (keyed as [roc_reads]) with the version Roc's order gives it there (see [loop_var]) *)
  mutable vars_at_loops : (int * (string * loop_var) list) list;
      (** each loop statement's node id, with every var the walk's Roc scoping has there, by its Roc name (`name_resolution`) *)
  mutable synthetic_reads : (int * Provenance.t) list;
      (** the reads the emitter adds on its own (a loop call's argument, a fold's accumulator), by their synthetic node's id ([synthetic_node_id]), with what each stands for *)
  mutable generated_reads : (int * string) list;
      (** the generated names the emitter reads through a Variable node of its own (`tuple_item_1`, `loop_1`), by that node's synthetic id, with the read's text (Provenance.generated) *)
  mutable let_values : (int * expression) list;
      (** each `name = value` of the definition, by its binding's node id (what [roc_reads] resolves a read to), with its value ([builtin_called]) *)
  mutable nested_list_guards : string list option;
      (** while a match branch's pattern is written ([match_patterns]), the guards its nested list patterns became; none elsewhere, where a nested list pattern is refused *)
  mutable nested_list_count : int;  (** the nested list patterns made binders so far in the function, for their names *)
  mutable field_binders : (int * (string * string)) list;
      (** each name a record pattern of a declared record binds, by its binding's node id, with the record's Roc name and the field (`error_hint`) *)
  mutable taken_out_binders : int list;
      (** the binders of a value taken out of its list by List.replace (`prev`): a match on it binds them, and a let of such a match binds its name; Roc's idiom of growing the item in place (`quadratic-string-build`) *)
}

(* An id for a node the emitter makes on its own: negative, so it is never
   roc-ast's, and no Roc read can carry a label meant for it. *)
let last_synthetic_node_id = ref 0

let synthetic_node_id () =
  decr last_synthetic_node_id;
  !last_synthetic_node_id

let fresh_definition_state () =
  { var_modes = []; try_names = []; has_return = false; in_raising_form = false; parameter_types = []; var_renames = []; annotation_types = []; loop_count = 0; ocaml_spellings = []; roc_reads = []; var_versions = []; vars_at_loops = []; synthetic_reads = []; generated_reads = []; let_values = []; nested_list_guards = None; nested_list_count = 0; field_binders = []; taken_out_binders = [] }

type environment = {
  refusals : Refusal.collector;
  types : Checked_types.index;
  names : Names.t;
  module_name : string;
  record_aliases : (string * string list) list;
      (** each record alias the module declares, by its Roc name, with its field names sorted *)
  weights : (string * int) list;  (** port/suspicion.txt: each marker kind's weight *)
  mutable loop_depth : int;  (** how many loops the construct being translated is inside *)
  recursion_groups : string list list;
      (** the call graph's strongly connected components: each function with those it can reach and be reached from *)
  imported_aliases : (string * string list) list;
      (** the run's other modules' record aliases, `Ast.Where`, each with its field names sorted *)
  pairs : string list list;
      (** port/pairs.txt: record shapes that are OCaml pairs, each its fields in order *)
  declared_unions : (string * string list) list;
      (** the run's declared unions, `Ast.Element`, each with its tags sorted *)
  calls_to : (string * expression list list) list;
      (** each of the module's functions with the argument lists of its calls in the run's reachable code *)
  is_printer : bool;  (** port/printers.txt lists the module: its strings are printed into the oracles *)
  alias_parameters : (string * int) list;  (** each generic alias the module declares, with its parameter count *)
  mutable uses_let_star : bool;  (** whether the module's text needs the `let*` of Try_syntax *)
  cut_over : string list;  (** the Roc modules past their cutover (front_end/): context, never written *)
  cut_over_shapes : Cut_over_shapes.t;  (** port/cut_over_shapes.txt: the cut-over records that hold fields in one *)
  equality_declared : Equality.declared list;  (** the run's declared types, for derived equality *)
  mutable equality_wanted : string list;  (** the declared types whose derived equality this module calls *)
  structural_types : string list;  (** the compared types `=` decides, as Equality.decide_structural found them *)
  builders : String_builders.t;  (** the run's string builders (string_builders.ml): Str fields that are Rbuilders *)
  totality : Totality.t;  (** the run's functions that never raise (totality.ml), for the order of evaluation *)
  named_arguments : Named_arguments.t;  (** the record parameters that are labelled arguments (named_arguments.ml) *)
  parameter_annotations : ((string * string) * type_expression list) list;
      (** each annotated function of the run, by (module, name), with its annotation's parameter types: what settles a call's record argument ([argument]) *)
  result_annotations : ((string * string) * type_expression) list;
      (** each annotated function of the run, by (module, name), with its annotation's result type, its unions named: what settles a matched call's error union ([error_hint]) *)
  options : Options.t;  (** the run's unions that are options (options.ml) *)
  faults : Faults.t;  (** the run's functions whose Err raises Fault (faults.ml) *)
  counts : Counts.t;  (** the count additions written as OCaml's `+` (counts.ml) *)
  mutable current_definition : definition_state;  (** what one definition's translation keeps (`definition_state`) *)
  roc_can_scopes : Can_bindings.held_module option;
      (** Roc's Can's bindings for the module (roc-types format 2), which every definition's walk is held to; none when the run has no format-2 file, which main.ml says *)
}

(* The weights of port/suspicion.txt: one `kind weight` a line. *)
let read_weights path =
  List.filter_map
    (fun line ->
      let line = String.trim line in
      if line = "" || line.[0] = '#' then None
      else
        match String.split_on_char ' ' line with
        | [ kind; weight ] -> Some (kind, Tool_output.int_field "weight" weight)
        | _ -> Tool_output.malformed "%s: not `kind weight`: %S" path line)
    (Tool_output.read_lines path)

(* A suspicion marker, on a line of its own, above what it marks. *)
let marker environment kind (node : _ located) why =
  let weight =
    match List.assoc_opt kind environment.weights with
    | Some weight -> weight
    | None -> Tool_output.malformed "port/suspicion.txt has no weight for %s" kind
  in
  let line = match node.span with Some span -> Printf.sprintf " (Roc line %d)" span.start.line | None -> "" in
  Printf.sprintf "\n(* port-suspect %d %s: %s%s *)\n" weight kind why line

(* The record aliases a module declares, for [environment]. *)
let record_aliases (m : roc_module) =
  List.filter_map
    (fun (d : type_declaration) ->
      match d.definition.shape with
      | Type_record fields -> Some (d.type_name, List.sort compare (List.map (fun f -> f.field_name) fields))
      | _ -> None)
    m.type_declarations

(* A record's OCaml type, and whether this module declares it. *)
type record_type = { ocaml_type : string; own : bool; roc_name : string  (** `Ast.ForLoop` *) }

(* A record field's OCaml name: names.txt's `Ast.ForLoop:body for_body`, keyed
   by the record type, else the field's own name. *)
let field_name environment ~roc_type field =
  let key = roc_type ^ ":" ^ field in
  if Names.is_renamed environment.names key then fst (Names.value environment.names key)
  else fst (Names.value environment.names field)

(* The declared record alias a checked type is: by its name, or, for this
   module's aliases, by its shape's field names when the checker printed
   the shape. *)
let rec record_alias environment (checked : Checked_type.t) =
  let own alias =
    (* A generic alias's arguments are left to OCaml: `_ at`. *)
    let wildcards =
      match List.assoc_opt alias environment.alias_parameters with
      | None | Some 0 -> ""
      | Some 1 -> "_ "
      | Some n -> "(" ^ String.concat ", " (List.init n (fun _ -> "_")) ^ ") "
    in
    Some { ocaml_type = wildcards ^ Names.type_name environment.names alias; own = true; roc_name = environment.module_name ^ "." ^ alias }
  in
  (* An alias of another named record (`Program : Ast.Block`) is that
     record: its fields are keyed by it in names.txt (`Ast.Block:scoping`). *)
  let rec aliased name seen =
    match List.find_opt (fun (d : Equality.declared) -> d.qualified = name) environment.equality_declared with
    | Some { declaration = { definition = { shape = Type_name other; _ }; type_parameters = []; _ }; module_name; _ }
      when not (List.mem name seen) ->
      aliased (Equality.qualify ~module_name other) (name :: seen)
    | _ -> name
  in
  match checked with
  | Named name -> (
    let name = aliased name [] in
    match String.rindex_opt name '.' with
    | Some at ->
      let qualifier = String.sub name 0 at and base = String.sub name (at + 1) (String.length name - at - 1) in
      if qualifier = environment.module_name then
        if List.mem_assoc base environment.record_aliases then own base else None
      else Some { ocaml_type = Names.ocaml_module environment.names qualifier ^ "." ^ Names.type_name environment.names base; own = false; roc_name = name }
    | None -> None)
  | Record { fields = [ ("after", _); ("before", _) ]; record_is_open = false }
    when not (List.exists (fun (_, f) -> f = [ "after"; "before" ]) environment.record_aliases) ->
    (* Str.split_first's record is the library's own. *)
    Some { ocaml_type = "Rstr.split"; own = false; roc_name = "Str.Split" }
  | Record { fields = [ ("list", _); ("prev", _) ]; record_is_open = false }
    when not (List.exists (fun (_, f) -> f = [ "list"; "prev" ]) environment.record_aliases) ->
    (* List.replace's record is the library's own (Rlist.replaced). *)
    Some { ocaml_type = "_ Rlist.replaced"; own = false; roc_name = "List.Replaced" }
  | Record { fields; record_is_open = false } ->
    let names = List.sort compare (List.map fst fields) in
    (* Whether a declared record's field types are the checked record's
       (Equality.payload_agrees, the one home of shape matching). *)
    let agrees q =
      match List.find_opt (fun (d : Equality.declared) -> d.qualified = q) environment.equality_declared with
      | Some d ->
        Equality.payload_agrees ~declared:environment.equality_declared ~module_name:d.module_name d.declaration.definition
          (Checked_type.Record { fields; record_is_open = false })
      | None -> false
    in
    let imported_of_names = List.filter (fun (_, alias_fields) -> alias_fields = names) environment.imported_aliases in
    (* This module's alias of the shape, unless its field types differ from
       the checked record's and another module's agree (KavaReaderFunctions'
       ProvedFunction and KavaState.Contracted share their field names). *)
    (* Of two own aliases of the shape's names (Heap.Property's `{ key,
       value }` beside Heap.held_standing's), the one whose types agree. *)
    let own_of_names = List.filter_map (fun (alias, alias_fields) -> if alias_fields = names then Some alias else None) environment.record_aliases in
    let own_found =
      match List.find_opt (fun alias -> agrees (environment.module_name ^ "." ^ alias)) own_of_names with
      | Some alias -> Some alias
      | None -> (match own_of_names with alias :: _ -> Some alias | [] -> None)
    in
    let own_stands alias =
      agrees (environment.module_name ^ "." ^ alias) || not (List.exists (fun (q, _) -> agrees q) imported_of_names)
    in
    (match own_found with
     | Some alias when own_stands alias -> own alias
     | _ -> (
       (* Another module's alias of this shape, when exactly one matches. *)
       let candidates = imported_of_names in
       (* Two declared types of one shape (field names): those whose field
          types are the checked record's: KavaState.contracted_parameters'
          `shape` is a union, KavaTypingAliases.Alias's a KavaTypes.Shape. *)
       let candidates =
         match (candidates, own_found) with
         | _ :: _ :: _, _ | _, Some _ -> (match List.filter (fun (q, _) -> agrees q) candidates with [] -> candidates | agreeing -> agreeing)
         | _ -> candidates
       in
       (* Still two: the one the function's annotation names. *)
       let candidates =
         match candidates with
         | _ :: _ :: _ -> List.filter (fun (q, _) -> List.mem q environment.current_definition.annotation_types) candidates
         | _ -> candidates
       in
       match candidates with
       | [ (qualified, _) ] ->
         let at = String.rindex qualified '.' in
         (* A generic alias's arguments are left to OCaml (`_ Parser_basics.parsed`). *)
         let wildcards =
           match List.find_opt (fun (d : Equality.declared) -> d.qualified = qualified) environment.equality_declared with
           | Some { declaration = { type_parameters = [ _ ]; _ }; _ } -> "_ "
           | Some { declaration = { type_parameters = (_ :: _ :: _ as many); _ }; _ } ->
             "(" ^ String.concat ", " (List.map (fun _ -> "_") many) ^ ") "
           | _ -> ""
         in
         Some
           { ocaml_type = wildcards ^ Names.ocaml_module environment.names (String.sub qualified 0 at) ^ "." ^ Names.type_name environment.names (String.sub qualified (at + 1) (String.length qualified - at - 1));
             own = false; roc_name = qualified }
       | _ -> None))
  | Constrained { constrained; _ } -> record_alias environment constrained
  | Record { fields; record_is_open = true } -> (
    (* An open record (a lambda's unannotated parameter): the one declared
       record that has all its fields. *)
    let names = List.map fst fields in
    let candidates =
      List.filter (fun (_, alias_fields) -> List.for_all (fun f -> List.mem f alias_fields) names) environment.record_aliases
      |> List.map (fun (alias, _) -> `Own alias)
    in
    let imported =
      List.filter (fun (_, alias_fields) -> List.for_all (fun f -> List.mem f alias_fields) names) environment.imported_aliases
      |> List.map (fun (q, _) -> `Imported q)
    in
    match candidates @ imported with
    | [ `Own alias ] -> own alias
    | [ `Imported q ] -> record_alias environment (Named q)
    | _ -> None)
  | Applied { constructor; arguments } -> (
    (* A generic record alias, `AstLines.At(Str)` or another module's
       `ParserBasics.Parsed(Str)`: the alias names the fields, and its
       arguments are left to OCaml (`_ parsed`). *)
    match String.rindex_opt constructor '.' with
    | Some at when String.sub constructor 0 at = environment.module_name ->
      let base = String.sub constructor (at + 1) (String.length constructor - at - 1) in
      if not (List.mem_assoc base environment.record_aliases) then None else own base
    | Some at when List.mem_assoc constructor environment.imported_aliases ->
      let wildcards =
        match arguments with [ _ ] -> "_ " | _ -> "(" ^ String.concat ", " (List.map (fun _ -> "_") arguments) ^ ") "
      in
      Some
        { ocaml_type =
            wildcards ^ Names.ocaml_module environment.names (String.sub constructor 0 at) ^ "."
            ^ Names.type_name environment.names (String.sub constructor (at + 1) (String.length constructor - at - 1));
          own = false; roc_name = constructor }
    | _ -> None)
  | _ -> None

(* Whether more than one declared record has the field, so a read of it
   must say which record type it reads. *)
let field_is_shared environment field =
  List.length (List.filter (fun (_, fields) -> List.mem field fields) environment.record_aliases) > 1

let refuse environment node kind =
  Refusal.refuse environment.refusals kind node;
  None

let refuse_here = refuse

let ( let* ) = Option.bind

(* Every item's text, or none when any item is refused (each still walked,
   so that every refusal inside is reported). *)
let all texts = if List.mem None texts then None else Some (List.filter_map Fun.id texts)

let checked_type environment (node : _ located) =
  Option.bind node.span (Checked_types.expression_type environment.types)

(* A written type as the checker would print it (`List(Dict(Str, U64))`):
   names qualified as [module_name] writes them, type variables replaced by
   [substitution] (a generic alias's arguments), none for what can't be. The
   one converter from written types to checked ones. *)
let rec checked_of_written ?(substitution = []) ~module_name (t : type_expression) : Checked_type.t option =
  match t.shape with
  | Type_variable v -> List.assoc_opt v substitution
  | Type_name n -> Some (Named (Equality.qualify ~module_name n))
  | Type_apply { constructor; arguments } ->
    let converted = List.map (checked_of_written ~substitution ~module_name) arguments in
    if List.mem None converted then None
    else Some (Applied { constructor = Equality.qualify ~module_name constructor; arguments = List.filter_map Fun.id converted })
  | _ -> None

(* An expression's type, looking through parentheses, which the checker
   gives no node of their own. *)
let rec value_type environment (e : expression) =
  match e.shape with
  | Parenthesized inner | Negate inner -> value_type environment inner
  | Variable { qualifier = None; base }
    when List.mem_assoc base environment.current_definition.parameter_types
         && (match checked_type environment e with
             | None | Some (Type_variable _ | Constrained _ | Record { record_is_open = true; _ }) -> true
             | Some _ -> false) ->
    (* An unannotated lambda's parameter, typed from where the lambda is used,
       only where the checker leaves it open. *)
    Some (List.assoc base environment.current_definition.parameter_types)
  | Field_access { record; field } when checked_type environment e = None ->
    (* The checker gives an inner read of a chain (`bound.parser` in
       `bound.parser.functions`) no type: the record's declared field says it. *)
    Option.bind (value_type environment record) (declared_field_type environment field)
  | _ -> checked_type environment e

(* A field's type, from the declaration of the record type it is read from:
   `ParserBasics.Parsed(Ast.Pattern)`'s `parser` is `ParserBasics.State`. *)
and declared_field_type environment field (record : Checked_type.t) =
  match record with
  | Record { fields; _ } when List.mem_assoc field fields -> Some (List.assoc field fields)
  | _ ->
  let qualified, arguments =
    match record with
    | Named n -> (Some n, [])
    | Applied { constructor; arguments } -> (Some constructor, arguments)
    | _ -> (Equality.resolve environment.equality_declared record, [])
  in
  Option.bind qualified (fun q ->
      match List.find_opt (fun (d : Equality.declared) -> d.qualified = q) environment.equality_declared with
      | Some { declaration = { definition = { shape = Type_record fields; _ }; type_parameters; _ }; module_name; _ } ->
        let substitution =
          if List.length arguments = List.length type_parameters then List.combine type_parameters arguments else []
        in
        let convert = checked_of_written ~substitution ~module_name in
        if List.length substitution <> List.length type_parameters then None
        else Option.bind (List.find_opt (fun f -> f.field_name = field) fields) (fun f -> convert f.field_type)
      | _ -> None)

(* Whether OCaml's compare tells values of a written type apart exactly as
   Roc's == does, so the library's Dict may be keyed by it: a Str, a whole
   number, or a record the run declares whose fields are all such
   (KavaOwnershipTypes.Variable, `{ scope, index }`). F64 (nan) is not.
   It reads the Roc record's fields: a record cut over by identity
   (KavaOwnershipTypes.Place is Lexer.TokenPlace) is compared by the hand
   type's, which holds today because both are `{ line; column }`. *)
let rec is_compare_key ?(seen = []) environment (t : type_expression) =
  match t.shape with
  | Type_name ("Str" | "U8" | "U32" | "U64" | "I64") -> true
  | Type_name name -> (
    let q = Equality.qualify ~module_name:environment.module_name name in
    match List.find_opt (fun (d : Equality.declared) -> d.qualified = q) environment.equality_declared with
    | Some { declaration = { definition = { shape = Type_record (_ :: _ as fields); _ }; type_parameters = []; _ }; module_name; _ } when not (List.mem q seen) ->
      List.for_all (fun (f : record_field_type) -> is_compare_key ~seen:(q :: seen) { environment with module_name } f.field_type) fields
    | _ -> false)
  | _ -> false

(* A checked type as a written one, for [type_text], by the one converter
   (Local_records.written_of_checked): a union no type declares is left as
   written (a Try's one bare error tag, which type_text makes an option).
   A lambda's `return` types its Early_return by it. *)
let rec written_of_checked environment (c : Checked_type.t) : type_expression option =
  let like = { id = 0; roc_kind = "checked"; span = None; shape = () } in
  let as_written tags =
    let tag (tag_name, payloads) =
      let payloads = List.map (written_of_checked environment) payloads in
      if List.mem None payloads then None else Some { tag_name; payload_types = List.filter_map Fun.id payloads }
    in
    let tags = List.map tag tags in
    if List.mem None tags then None else Some { like with shape = Type_tag_union (List.filter_map Fun.id tags) }
  in
  Local_records.written_of_checked ~unresolved_union:as_written ~declared:environment.equality_declared ~like c

(* The support library module for a builtin Roc module. *)
let library_module = function
  | "List" -> Some "Rlist"
  | "Str" -> Some "Rstr"
  | "Dict" -> Some "Rdict"
  | "Set" -> Some "Rset"
  | "Box" -> Some "Rbox"
  | "Try" -> Some "Rtry"
  (* F32 for its methods alone (Math.fround's to_f64): it is no
     number_module, so it takes no operator, and item_equality leaves it out. *)
  | ("U8" | "U32" | "I32" | "U64" | "I64" | "F32" | "F64") as number -> Some number
  | _ -> None

(* The library module a method call's receiver type dispatches to. *)
let receiver_module = function
  | Applied { constructor; _ } -> library_module constructor
  | Named name -> library_module name
  | _ -> None

(* The equality the library uses for a list's items, by their type. *)
let item_equality = function
  | Applied { constructor = "List"; arguments = [ Named item ] } -> (
    match library_module item with
    | Some ("Rlist" | "Rdict" | "Rset" | "Rbox" | "Rtry" | "F32") | None -> None
    | Some m -> Some (m ^ ".is_eq"))
  | _ -> None

(* The item types List.sum adds, each with its zero's OCaml text: Roc's sum
   is the item type's own `+` from its default (Builtin.roc's List.sum), so
   Rlist.sum takes that number module's checked plus. A type with no plus in
   the library (I32) is none of them, and its sum is refused. *)
let summed_items = [ ("U8", "0"); ("U32", "0"); ("U64", "0"); ("I64", "0"); ("F64", "0.") ]

(* Rlist.sum's labelled arguments for a list of [list_type], or none when
   its item type isn't one summed_items holds. *)
let sum_arguments = function
  | Some (Applied { constructor = "List"; arguments = [ Named item ] }) ->
    Option.map (fun zero -> [ "~plus:" ^ item ^ ".plus"; "~zero:" ^ zero ]) (List.assoc_opt item summed_items)
  | _ -> None

(* The Dec methods a whole-number Dec takes, each with the I64 function it
   is and its count of arguments (see the Method_call case): Roc's
   saturation is at Dec's bounds, past 63 bits, where I64's checked step
   crashes instead; a whole Dec's to_f64 is its int's, exact to 2^53
   (Vm.array_from!'s index counter). *)
let dec_methods = [ ("minus_saturated", ("minus", 1)); ("plus_saturated", ("plus", 1)); ("to_f64", ("to_f64", 0)) ]

(* The support library module for a number type the checker names. *)
let number_module = function
  | ("U8" | "U32" | "I32" | "U64" | "I64" | "F64") as number -> Some number
  | _ -> None

(* A Roc string literal's text, its escapes decoded, or none for an escape
   this rule doesn't read. *)
let decode_roc_text raw =
  let out = Buffer.create (String.length raw) in
  let n = String.length raw in
  let rec from i =
    if i >= n then true
    else if raw.[i] <> '\\' then (
      Buffer.add_char out raw.[i];
      from (i + 1))
    else if i + 1 >= n then false
    else
      let decoded =
        match raw.[i + 1] with
        | '\\' -> Some '\\'
        | '"' -> Some '"'
        | '\'' -> Some '\''
        | 'n' -> Some '\n'
        | 't' -> Some '\t'
        | 'r' -> Some '\r'
        | '$' -> Some '$'
        | _ -> None
      in
      match decoded with
      | Some c ->
        Buffer.add_char out c;
        from (i + 2)
      | None -> false
  in
  if from 0 then Some (Buffer.contents out) else None

(* A character literal's byte: `'n'` is 110. *)
let character_code raw =
  match decode_roc_text (String.sub raw 1 (String.length raw - 2)) with
  | Some decoded when String.length decoded = 1 -> Some (Char.code decoded.[0])
  | _ -> None

(* Whether an integer literal's magnitude is 2^62 or more, which OCaml's int
   (63 bits) can't hold as written: OCaml 4.14 reads a decimal 2^62 as
   min_int and wraps a hex literal up to 2^63 - 1 silently
   (0x7FF8000000000000 is -2251799813685248). [raw] is Roc's source text: an
   optional `-`, an optional 0x, 0o or 0b, and digits with `_`s. Text of any
   other shape stops the transpiler, so no literal goes unchecked. *)
let is_past_62_bits (raw : string) : bool =
  let unsigned = if String.starts_with ~prefix:"-" raw then String.sub raw 1 (String.length raw - 1) else raw in
  let prefix = if String.length unsigned >= 2 then String.lowercase_ascii (String.sub unsigned 0 2) else "" in
  let base = match prefix with "0x" -> 16 | "0o" -> 8 | "0b" -> 2 | _ -> 10 in
  let first = if base = 10 then 0 else 2 in
  let digit c =
    let d = match c with '0' .. '9' -> Char.code c - Char.code '0' | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10 | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10 | _ -> base in
    if d >= base then invalid_arg ("Translate.is_past_62_bits: an integer literal of an unknown shape: " ^ raw) else d
  in
  (* [value] * base + d passes max_int (2^62 - 1) exactly when [value]
     passes (max_int - d) / base, so the value never wraps. *)
  let rec past i value =
    if i = String.length unsigned then false
    else if unsigned.[i] = '_' then past (i + 1) value
    else
      let d = digit unsigned.[i] in
      value > (max_int - d) / base || past (i + 1) ((value * base) + d)
  in
  if String.length unsigned = first then invalid_arg ("Translate.is_past_62_bits: an integer literal with no digits: " ^ raw) else past first 0

let parenthesized text = "(" ^ text ^ ")"

(* A `var` variable is spelled with its `$`, which OCaml's name drops. *)
let is_var name = String.length name > 0 && name.[0] = '$'

let var_name environment name =
  match List.assoc_opt name environment.current_definition.var_renames with
  | Some renamed -> renamed
  | None -> fst (Names.value environment.names (if is_var name then String.sub name 1 (String.length name - 1) else name))

(* The name generated code binds (`evaluated_1`, `tuple_item_1`, `tried_1`,
   `loop_1`): [candidate], or where the definition reads or binds a name
   OCaml spells so, [candidate] primed (`evaluated_1'`), a spelling no Roc
   name can take. So a generated name never captures a Roc one. *)
let generated_name environment candidate =
  if List.mem candidate environment.current_definition.ocaml_spellings then candidate ^ "'" else candidate

(* Names that are exactly a preposition, which are flagged, never renamed blindly. *)
let prepositions = [ "at"; "under"; "of"; "in"; "to"; "for"; "by"; "from"; "with"; "on"; "after"; "before" ]

let preposition_note environment (node : _ located) ocaml =
  (* `in_`, a keyword renamed, is still the preposition. *)
  let bare = if String.length ocaml > 1 && ocaml.[String.length ocaml - 1] = '_' then String.sub ocaml 0 (String.length ocaml - 1) else ocaml in
  if List.mem bare prepositions then marker environment "bare-preposition-name" node (ocaml ^ " is a preposition alone") else ""

(* A bound name's OCaml name, with a marker when a keyword forced a rename.
   A pattern can't bind a var's `$` name: OCaml has no such name. *)
let bound_name ?provenance environment (node : _ located) name =
  if is_var name then refuse environment node (Var_in_pattern name)
  else
    let ocaml, renamed = Names.value environment.names name in
    let note = if renamed then marker environment "keyword-rename" node (name ^ " is an OCaml keyword") else "" in
    let provenance = match provenance with Some p -> p | None -> Provenance.Roc_binder node.id in
    Some (Provenance.emit ~provenance ocaml, note ^ preposition_note environment node ocaml)

(* What a read of [base] at [e] stands for, by the walk's Roc scoping
   (`name_resolution`): a var's read, its binding and version; a read the
   emitter added on its own, what it registered for that node. *)
let read_provenance environment (e : _ located) base : Provenance.t =
  let state = environment.current_definition in
  match List.assoc_opt (e.id, base) state.roc_reads with
  | Some (Some binder) when is_var base -> (
    match List.assoc_opt (e.id, base) state.var_versions with
    | Some version -> Roc_var_read { var = binder; version; read = Some e.id }
    | None -> Unresolved (Printf.sprintf "no-version-for-%s-at-node-%d" base e.id))
  | Some (Some binder) -> Roc_read { binder; read = e.id }
  | Some None -> Module_value (environment.module_name ^ "." ^ base)
  | None -> (
    match List.assoc_opt e.id state.synthetic_reads with
    | Some provenance -> provenance
    | None -> Unresolved (Printf.sprintf "no-Roc-resolution-for-%s-at-node-%d" base e.id))

(* The var a statement at [s] (an assignment) names, by the walk's Roc scoping. *)
let assigned_var environment (s : _ located) variable =
  match List.assoc_opt (s.id, variable) environment.current_definition.roc_reads with
  | Some (Some binder) -> Some binder
  | _ -> None

(* The binder an assignment writes in a shadowing form: the var's version [s]. *)
let assigned_binder environment (s : _ located) variable : Provenance.t =
  match assigned_var environment s variable with
  | Some var -> Roc_var_binder { var; version = Some s.id }
  | None -> Unresolved (Printf.sprintf "no-Roc-binding-for-%s-at-node-%d" variable s.id)

(* A ref's assignment reads the ref: the version before it. *)
let assigned_read environment (s : _ located) variable : Provenance.t =
  match (assigned_var environment s variable, List.assoc_opt (s.id, variable) environment.current_definition.var_versions) with
  | Some var, Some version -> Roc_var_read { var; version; read = Some s.id }
  | _ -> Unresolved (Printf.sprintf "no-Roc-binding-for-%s-at-node-%d" variable s.id)

(* The vars the walk's Roc scoping has at a loop statement. *)
let loop_vars environment (s : _ located) =
  Option.value ~default:[] (List.assoc_opt s.id environment.current_definition.vars_at_loops)

let loop_var environment (s : _ located) variable k : Provenance.t =
  match List.assoc_opt variable (loop_vars environment s) with
  | Some v -> k v
  | None -> Unresolved (Printf.sprintf "no-var-%s-at-loop-%d" variable s.id)

(* A loop's binder of a var: its version at the loop body's entry, [body]. *)
let loop_var_binder environment s ~(body : _ located) variable =
  loop_var environment s variable (fun v -> Roc_var_binder { var = v.var_binding; version = Some body.id })

(* A read of a var as the loop starts. *)
let loop_var_read_before environment s variable =
  loop_var environment s variable (fun v -> Roc_var_read { var = v.var_binding; version = v.version_before; read = None })

(* A read of a var at the end of the loop's body (the next round's value). *)
let loop_var_read_at_body_end environment s variable =
  loop_var environment s variable (fun v -> Roc_var_read { var = v.var_binding; version = v.version_at_body_end; read = None })

(* A tag's constructor: Roc's `Err` is OCaml's `Error`; a tag spelled as one
   generated code relies on is refused unless names.txt renames it. *)
let constructor ?roc_type environment (node : _ located) tag =
  (* A tag two unions of one group share is renamed per union: names.txt's
     `Ast.ObjectPart:Spread object_spread`. *)
  let keyed = Option.map (fun t -> t ^ ":" ^ tag) roc_type in
  (* An option's tag (options.ml) is `Some` or `None`. *)
  let option_tag =
    match roc_type with
    | Some t -> (match Options.written_tag environment.options ~roc_type:t tag with Some written -> Options.Written written | None -> Options.Plain)
    | None -> Options.untyped_tag environment.options ~declared_unions:environment.declared_unions tag
  in
  match option_tag with
  | Options.Written written -> Some (Options.written_text written)
  | Options.Ambiguous_option candidates -> refuse environment node (Option_tag_ambiguous { tag; candidates })
  | Options.Plain ->
  match keyed with
  | Some key when Names.is_renamed environment.names key ->
    let qualifier =
      match roc_type with
      | Some t -> (
        match String.index_opt t '.' with
        | Some at when String.sub t 0 at <> environment.module_name -> Names.ocaml_module environment.names (String.sub t 0 at) ^ "."
        | _ -> "")
      | None -> ""
    in
    Some (qualifier ^ fst (Names.value environment.names key))
  | _ ->
  match tag with
  | "Err" -> Some "Error"
  | "Ok" -> Some "Ok"
  | _ when List.mem tag Names.reserved_constructors && not (Names.is_renamed environment.names tag) ->
    refuse environment node (Reserved_name tag)
  | _ ->
    (* Another module's union's tag is qualified, as OCaml can't always tell. *)
    let qualifier =
      match roc_type with
      | Some t -> (
        match String.index_opt t '.' with
        | Some at when String.sub t 0 at <> environment.module_name -> Names.ocaml_module environment.names (String.sub t 0 at) ^ "."
        | _ -> "")
      | None -> (
        (* Untyped here: the module whose declared unions have the tag, when
           that is one module and not this one. *)
        let modules =
          List.sort_uniq compare
            (List.filter_map
               (fun (q, tags) -> if List.mem tag tags then Some (String.sub q 0 (String.index q '.')) else None)
               environment.declared_unions)
        in
        match modules with [ m ] when m <> environment.module_name -> Names.ocaml_module environment.names m ^ "." | _ -> "")
    in
    Some (qualifier ^ Names.constructor environment.names tag)

(* A tag built where another union of its union's module has a tag of the
   same name (KavaChecks' parameter_shape and contract_result both have
   Typed): OCaml takes the module's last such constructor unless the type is
   known, so the value is written with its union's type. *)
let ascribed environment ~roc_type tag text =
  let module_of q = String.sub q 0 (String.index q '.') in
  match roc_type with
  | Some q
    when String.contains q '.'
         && List.exists (fun (other, tags) -> other <> q && String.contains other '.' && module_of other = module_of q && List.mem tag tags) environment.declared_unions -> (
    let qualifier = module_of q and base = String.sub q (String.index q '.' + 1) (String.length q - String.index q '.' - 1) in
    let local = Names.type_name environment.names base in
    Printf.sprintf "(%s : %s)" text (if qualifier = environment.module_name then local else Names.ocaml_module environment.names qualifier ^ "." ^ local))
  | _ -> text

(* The nominal union a tag belongs to, by the checker's type at its node. *)
let union_of environment checked =
  match checked with
  | Some (Named name) when String.contains name '.' -> Some name
  | Some (Tag_union { tags; union_is_open = false } as shape) -> (
    (* A union the checker printed as its shape: the run's one declared union
       of these tags and payloads, or the one it narrows (a lambda's
       `[Name(c, ...)]`). *)
    match Equality.resolve environment.equality_declared shape with
    | Some qualified -> Some qualified
    | None -> Equality.narrowing_of environment.equality_declared tags)
  | _ -> None

let expression_union environment (node : _ located) =
  union_of environment (Option.bind node.span (Checked_types.expression_type environment.types))

let pattern_union environment (node : _ located) =
  union_of environment (Option.bind node.span (Checked_types.pattern_type environment.types))

(* Whether a function body needs the Return exception: a `return` or a `?`
   anywhere in it outside an inner lambda. *)
let rec needs_return (e : expression) =
  match e.shape with
  | Try_or_return _ | Return_expression _ -> true
  | Lambda _ -> false
  | Block statements -> List.exists statement_needs_return statements
  | _ -> List.exists needs_return (parts e)

and statement_needs_return (s : statement) =
  match s.shape with Return _ -> true | _ -> List.exists needs_return (statement_parts s)

(* Each `name = value` in a definition, by its binding's node id. *)
let let_values (body : expression) =
  List.concat_map
    (fun (e : expression) ->
      match e.shape with
      | Block statements ->
        List.filter_map
          (fun (s : statement) -> match s.shape with Let { pattern = { shape = Binding _; id; _ }; bound } -> Some (id, bound) | _ -> None)
          statements
      | _ -> [])
    (Reachability.subexpressions body)

(* The builtin an expression calls, as Roc names it (`List.find_first`),
   so a match on its result can name its errors. *)
(* The error union a matched value's Err holds, from the run's annotations,
   for a tag the checker leaves unnamed: `Err(Unsupported(why))` where the
   checker prints `[Unsupported(Str)]` and several unions the module sees
   have that one tag (Inspect.line_of_error, Canvas.effect_of_error). The
   value is a call of an annotated function of the run whose result is
   `Try(_, U)` with U named (ValueRules.text_of's is Inspect.line_of_error,
   once merged), a name a record pattern bound to such a field of a declared
   record (`{ machine, listed } = BuiltinRules.array_from_values(...)`), or
   a tuple of those, item by item. *)
type error_hint = Error_union of string | Hint_items of error_hint option list

let rec error_hint environment (e : expression) =
  let qualified module_name name = if String.contains name '.' then name else module_name ^ "." ^ name in
  let of_try module_name (t : type_expression) =
    match t.shape with
    | Type_apply { constructor = "Try"; arguments = [ _; { shape = Type_name union; _ } ] } -> Some (Error_union (qualified module_name union))
    | _ -> None
  in
  match e.shape with
  | Parenthesized inner -> error_hint environment inner
  | Call { callee = { shape = Variable { qualifier; base }; _ }; _ } -> (
    let module_name = Option.value qualifier ~default:environment.module_name in
    match List.assoc_opt (module_name, base) environment.result_annotations with
    | Some result -> of_try module_name result
    | None -> None)
  | Tuple items ->
    let hints = List.map (error_hint environment) items in
    if List.for_all Option.is_none hints then None else Some (Hint_items hints)
  | Variable { qualifier = None; base } -> (
    match List.assoc_opt (e.id, base) environment.current_definition.roc_reads with
    | Some (Some binder) -> (
      match List.assoc_opt binder environment.current_definition.field_binders with
      | Some (record, field) -> (
        match List.find_opt (fun (d : Equality.declared) -> d.qualified = record) environment.equality_declared with
        | Some { declaration = { definition = { shape = Type_record fields; _ }; _ }; module_name; _ } -> (
          match List.find_opt (fun (f : record_field_type) -> f.field_name = field) fields with
          | Some f -> of_try module_name f.field_type
          | None -> None)
        | _ -> None)
      | None -> None)
    | _ -> None)
  | _ -> None

let rec builtin_called environment (e : expression) =
  match e.shape with
  | Variable { qualifier = None; base } -> (
    (* A name bound to a builtin's call (`named = xs.find_first(p)`, then
       `match named`) is that call's result, the library's own. *)
    match List.assoc_opt (e.id, base) environment.current_definition.roc_reads with
    | Some (Some binder) -> Option.bind (List.assoc_opt binder environment.current_definition.let_values) (builtin_called environment)
    | _ -> None)
  | Call { callee = { shape = Variable { qualifier = Some q; base }; _ }; _ } when library_module q <> None ->
    Some (q ^ "." ^ base)
  | Method_call { receiver; method_name; _ } -> (
    match value_type environment receiver with
    | Some (Applied { constructor; _ }) when library_module constructor <> None -> Some (constructor ^ "." ^ method_name)
    | Some (Named name) when library_module name <> None -> Some (name ^ "." ^ method_name)
    | Some (Named q)
      when List.exists
             (fun (d : Equality.declared) ->
               d.qualified = q && match d.declaration.definition.shape with Type_apply { constructor = "List"; _ } -> true | _ -> false)
             environment.equality_declared ->
      (* A list alias's method is the list's. *)
      Some ("List." ^ method_name)
    | _ -> None)
  | _ -> None

(* The names a pattern binds, each with its Binding node: a binding's
   identity for Provenance. Alternatives bind the first's names, as Roc's
   Can does (Can.zig:14252). *)
let rec pattern_bindings (p : pattern) =
  match p.shape with
  | Binding name -> [ (name, p) ]
  | Tag_pattern { payloads; _ } | Tuple_pattern payloads | List_pattern payloads -> List.concat_map pattern_bindings payloads
  | Alternatives (first :: _) -> pattern_bindings first
  | Record_pattern fields -> List.concat_map (fun (_, bound) -> pattern_bindings bound) fields
  (* `MapOf(_) as cell`: the name's binding is the whole pattern, as Roc's Can's is. *)
  | As_pattern { inner; name } -> (name, p) :: pattern_bindings inner
  | Alternatives [] | String_pattern _ | Wildcard | Character_pattern _ | Integer_pattern _ | Unread_pattern _ -> []

(* The names a pattern binds. *)
let pattern_binds (p : pattern) = List.map fst (pattern_bindings p)

(* Every name bound inside an expression, each with whether it is a `var`
   (its `$` dropped, as OCaml spells it). *)
let rec binders (e : expression) =
  let plain names = List.map (fun n -> (n, false)) names in
  let inside = List.concat_map binders (parts e) in
  match e.shape with
  | Block statements -> List.concat_map statement_binders statements
  | Lambda { parameters; _ } -> plain (List.concat_map pattern_binds parameters) @ inside
  | Match { branches; _ } -> plain (List.concat_map (fun (b : branch) -> pattern_binds b.pattern) branches) @ inside
  | _ -> inside

and statement_binders (s : statement) =
  let inside = List.concat_map binders (statement_parts s) in
  match s.shape with
  | Let { pattern; _ } -> List.map (fun n -> (n, false)) (pattern_binds pattern) @ inside
  | Var { variable; _ } -> (String.sub variable 1 (String.length variable - 1), true) :: inside
  | For { item; _ } -> List.map (fun n -> (n, false)) (pattern_binds item) @ inside
  | _ -> inside

(* A nominal type's function by its Roc path (`Ast.Expression`, `is_eq`):
   port/names.txt names it (`Ast.Expression.is_eq expression_is_eq`), and
   another module's is reached through that module. *)
let nominal_function environment qualified_type method_name =
  let key = qualified_type ^ "." ^ method_name in
  if not (Names.is_renamed environment.names key) then None
  else
    let ocaml = fst (Names.value environment.names key) in
    let roc_module = String.sub qualified_type 0 (String.index qualified_type '.') in
    Some (if roc_module = environment.module_name then ocaml else Names.ocaml_module environment.names roc_module ^ "." ^ ocaml)

(* A module's function by name: names.txt's `ParserBasics.advance next_state`,
   keyed by the module so no local of that name is renamed, else the name. *)
let function_name environment ~module_name base =
  let key = module_name ^ "." ^ base in
  if Names.is_renamed environment.names key then fst (Names.value environment.names key)
  else fst (Names.value environment.names base)

(* Whether `=` is Roc's `==` on a Try: its ok a whole number, Str or Bool,
   and its error a closed union of bare tags (`Try(U8, [OutOfBounds])`), so
   every value is an int, a string, a bool or a constant constructor,
   whether it is written as a result or an option (options.ml). *)
let is_plain_try (t : Checked_type.t) =
  match t with
  | Applied { constructor = "Try"; arguments = [ Named ("U8" | "U32" | "U64" | "I64" | "Str" | "Bool"); Tag_union { tags = _ :: _ as tags; union_is_open = false } ] } ->
    List.for_all (fun (_, payloads) -> payloads = []) tags
  | _ -> false

(* The derived equality for a checked type, `Equality.token_kind_is_eq`, noting
   that the module calls it; none when the type isn't a declared one. *)
let derived_equality environment (t : Checked_type.t) =
  match Equality.resolve environment.equality_declared t with
  | None -> None
  | Some qualified when Equality.hand_written environment.names qualified <> None -> Equality.hand_written environment.names qualified
  | Some qualified ->
    if not (List.mem qualified environment.equality_wanted) then
      environment.equality_wanted <- environment.equality_wanted @ [ qualified ];
    if List.mem qualified environment.structural_types then Some Equality.structural_equality
    else Some (Equality.reference ~cut_over:environment.cut_over ~from:(Equality.Module environment.module_name) environment.names qualified)

(* A record of one declared type where Roc's structural types let another
   of the same shape stand (Lexer.TokenPlace where Ast.Where is due): the
   value repacked field by field, with a duplicate-shape marker. *)
let repacked environment ~(value : expression) ~expected text =
  (* A shape the checker printed is the declared record it resolves to. *)
  let expected =
    match expected with
    | Checked_type.Record _ -> (match record_alias environment expected with Some r -> Checked_type.Named r.roc_name | None -> expected)
    | _ -> expected
  in
  (* A field read is its record's declared field type (the checker prints
     the shape, which can't say which of two same-shaped records it is). *)
  let given =
    match value.shape with
    | Field_access { record; field } -> (
      match Option.bind (value_type environment record) (fun r -> match r with Checked_type.Named _ | Applied _ -> declared_field_type environment field r | _ -> None) with
      | Some t -> Some t
      | None -> value_type environment value)
    | _ -> value_type environment value
  in
  match (given, expected) with
  | Some (Named given), Named wanted when given <> wanted -> (
    let fields_of q =
      List.find_map
        (fun (d : Equality.declared) ->
          if d.qualified <> q then None
          else match d.declaration.definition.shape with
            | Type_record fields -> Some (List.sort compare (List.map (fun f -> f.field_name) fields))
            | _ -> None)
        environment.equality_declared
    in
    match (fields_of given, fields_of wanted, record_alias environment (Named wanted)) with
    | Some a, Some b, Some { ocaml_type; roc_name; _ } when a = b ->
      let given_alias = record_alias environment (Named given) in
      let given_roc = match given_alias with Some r -> r.roc_name | None -> given in
      let given_type = match given_alias with Some r -> r.ocaml_type | None -> "_" in
      let repacked = Provenance.generated "repacked" in
      marker environment "duplicate-shape" value (Printf.sprintf "%s repacked as %s, the same shape" given wanted)
      ^ Printf.sprintf "(let %s : %s = %s in ({ %s } : %s))" repacked.binder given_type text
          (String.concat "; "
             (List.map (fun f -> field_name environment ~roc_type:roc_name f ^ " = " ^ repacked.read ^ "." ^ field_name environment ~roc_type:given_roc f) a))
          ocaml_type
    | _ -> text)
  | _ -> text

(* A marker when Roc's `{}` is used as data: an argument or a list item. *)
let unit_as_data environment node (items : expression list) =
  if List.exists (fun (i : expression) -> match i.shape with Record { base = None; fields = [] } -> true | _ -> false) items
  then marker environment "unit-as-data" node "Roc's {} used as data: () here"
  else ""

(* The field order of the pair port/pairs.txt makes of these fields, if any. *)
let pair_order environment labels =
  List.find_opt (fun order -> List.sort compare order = List.sort compare labels) environment.pairs

(* port/pairs.txt: one pair a line, its two fields in order. *)
let read_pairs path =
  List.filter_map
    (fun line ->
      let line = String.trim line in
      if line = "" || line.[0] = '#' then None
      else match String.split_on_char ' ' line with
        | [ first; second ] -> Some [ first; second ]
        | _ -> Tool_output.malformed "%s: not `first second`: %S" path line)
    (Tool_output.read_lines path)

(* Whether a `return` or `?` sits inside a loop's body. *)
let rec loop_needs_return (e : expression) =
  match e.shape with
  | Block statements ->
    List.exists
      (fun (s : statement) ->
        match s.shape with
        | While { body; _ } | For { body; _ } -> needs_return body
        | _ -> List.exists loop_needs_return (statement_parts s))
      statements
  | Lambda _ -> false
  | _ -> List.exists loop_needs_return (parts e)

(* Unannotated inline lambdas' parameters typed from their use: a lambda
   written inline and passed to a list's method (`cases.any(|c|
   ...)`) takes the list's item type. A lambda bound to a name is not this
   rule's: Roc generalizes it, and generalized_lambdas.ml types it from the
   checker's instance at its reads. *)
let lambda_parameter_types environment (body : expression) =
  let rec subexpressions (e : expression) =
    let inner = match e.shape with Block statements -> List.concat_map statement_parts statements | _ -> parts e in
    e :: List.concat_map subexpressions inner
  in
  (* A name is a binding's identity only when the function binds it once:
     then every read of it reads that binding. *)
  let bound_once name = List.length (List.filter (fun (n, _) -> n = name) (binders body)) = 1 in
  let list_item receiver =
    match value_type environment receiver with Some (Applied { constructor = "List"; arguments = [ item ] }) -> Some item | _ -> None
  in
  List.concat_map
    (fun (e : expression) ->
      match e.shape with
      | Method_call { receiver; arguments = [ { shape = Lambda { parameters = [ { shape = Binding p; _ } ]; _ }; _ } ]; _ } when bound_once p -> (
        match list_item receiver with Some item -> [ (p, item) ] | None -> [])
      | _ -> [])
    (subexpressions body)

(* Every `var` declared in an expression, with its initial value. *)
let rec var_initials (e : expression) =
  let inside = List.concat_map var_initials (parts e) in
  match e.shape with
  | Block statements ->
    List.concat_map
      (fun (s : statement) ->
        (match s.shape with Var { variable; initial } -> [ (variable, initial) ] | _ -> [])
        @ List.concat_map var_initials (statement_parts s))
      statements
  | _ -> inside

(* Every `var` a body assigns (`$x = e`), with each assignment. *)
let rec vars_assigned (e : expression) =
  match e.shape with
  | Block statements ->
    List.concat_map
      (fun (s : statement) -> (match s.shape with Assign { variable; _ } -> [ variable ] | _ -> []) @ List.concat_map vars_assigned (statement_parts s))
      statements
  | _ -> List.concat_map vars_assigned (parts e)

(* The `var`s a lambda's body reads or assigns but doesn't declare: what
   Var_capture refuses. A lambda's own vars are its own (`is_function_in =
   |first, end| { var $at = first ... }`); one declared under the name of a
   var in scope outside it is name_resolution's Var_shadows_var. *)
let captured_vars (body : expression) =
  let own = List.map fst (var_initials body) in
  let touched = List.filter_map (fun (n : name) -> if n.qualifier = None && is_var n.base then Some n.base else None) (Module_report.names_read body) @ vars_assigned body in
  List.filter (fun v -> not (List.mem v own)) (List.sort_uniq compare touched)

(* The type names an annotation mentions, qualified as written (`Ast.Where`). *)
let rec annotation_type_names (t : type_expression) =
  match t.shape with
  | Type_name n -> [ n ]
  | Type_apply { constructor; arguments } -> constructor :: List.concat_map annotation_type_names arguments
  | Type_function { parameters; result } -> List.concat_map annotation_type_names (result :: parameters)
  | Type_record fields -> List.concat_map (fun f -> annotation_type_names f.field_type) fields
  | Type_tag_union tags -> List.concat_map (fun t -> List.concat_map annotation_type_names t.payload_types) tags
  | Type_tuple items -> List.concat_map annotation_type_names items
  | Type_variable _ | Unread_type _ -> []

(* A pattern. A record pattern is annotated with its declared type: the
   checker's, or else [expected], the OCaml type its place gives it. *)
(* Whether a record pattern of [roc_type] binds a field a cut-over record
   holds inside another (port/cut_over_shapes.txt): no rule reads it yet. *)
let binds_grouped_field environment ~roc_type fields =
  List.exists (fun (label, _) -> Cut_over_shapes.group_holding environment.cut_over_shapes ~holder:roc_type label <> None) fields

(* An or-pattern's alternatives, each binder of a name carrying the first
   alternative's node: OCaml's or-pattern binds one ident per name, and
   Roc's the first alternative's binders (Can.zig:14252). *)
let alternatives_as_first (alternatives : pattern list) =
  let first_nodes = match alternatives with first :: _ -> pattern_bindings first | [] -> [] in
  let rec as_first (p : pattern) : pattern =
    match p.shape with
    | Binding name -> (match List.assoc_opt name first_nodes with Some (first : pattern) -> { p with id = first.id } | None -> p)
    | Tag_pattern { tag; payloads } -> { p with shape = Tag_pattern { tag; payloads = List.map as_first payloads } }
    | Tuple_pattern items -> { p with shape = Tuple_pattern (List.map as_first items) }
    | List_pattern items -> { p with shape = List_pattern (List.map as_first items) }
    | Record_pattern fields -> { p with shape = Record_pattern (List.map (fun (l, b) -> (l, as_first b)) fields) }
    | Alternatives inner -> { p with shape = Alternatives (List.map as_first inner) }
    | As_pattern { inner; name } ->
      let id = match List.assoc_opt name first_nodes with Some (first : pattern) -> first.id | None -> p.id in
      { p with id; shape = As_pattern { inner = as_first inner; name } }
    | Wildcard | Character_pattern _ | String_pattern _ | Integer_pattern _ | Unread_pattern _ -> p
  in
  List.map as_first alternatives

let rec pattern ?expected ?builtin ?value_alias ?error_hint environment (p : pattern) : string option =
  match p.shape with
  | Binding name ->
    let* ocaml, note = bound_name environment p name in
    Some (note ^ ocaml)
  | Wildcard -> Some "_"
  | Tag_pattern { tag = "True"; payloads = [] } -> Some "true"
  | Tag_pattern { tag = "False"; payloads = [] } -> Some "false"
  | Tag_pattern { tag; payloads = [ ({ shape = Record_pattern fields; _ } as payload) ] } when Options.inline_record_match p <> None ->
    (* A tag whose one payload is a record, inline or an alias's:
       `Local({ hops, index })` is `Local { hops = hops; index = index; _ }`;
       an alias's fields take its names (`While { while_test = test; ... }`). *)
    let roc_type =
      match Option.bind (Option.bind payload.span (Checked_types.pattern_type environment.types)) (record_alias environment) with
      | Some r -> r.roc_name
      | None -> ""
    in
    if binds_grouped_field environment ~roc_type fields then refuse environment p (Grouped_field roc_type)
    else
    let field (label, bound) =
      let* bound = pattern environment bound in
      Some (field_name environment ~roc_type label ^ " = " ^ bound)
    in
    let fields = all (List.map field fields) in
    let* constructor = constructor ?roc_type:(pattern_union environment p) environment p tag in
    let* fields = fields in
    Some (Printf.sprintf "%s { %s; _ }" constructor (String.concat "; " fields))
  | Tag_pattern { tag = ("Ok" | "Err") as tag; payloads }
    when builtin = None && Options.is_optional_result environment.options (Option.bind p.span (Checked_types.pattern_type environment.types)) ->
    (* A result whose error is one bare tag is an option (options.ml), but
       a builtin's, which is the library's result whatever its shape
       (KavaTypingAliases' `find_first` match, whose `Try(Written,
       [NotFound])` some function of the run returns as an option). *)
    if tag = "Err" then Some "None"
    else
      let* payloads = all (List.map (pattern environment) payloads) in
      Some ("Some (" ^ String.concat ", " payloads ^ ")")
  | Tag_pattern { tag; payloads } -> (
    (* Inside `Err(...)` of a builtin's result, the builtin's own error name. *)
    let builtin_error = Option.bind builtin (fun builtin -> Names.builtin_error environment.names ~builtin tag) in
    (* Inside `Err(...)` of a value whose error union the annotations name (error_hint), that union, when the checker names none. *)
    let roc_type =
      match (pattern_union environment p, error_hint) with
      | Some t, _ -> Some t
      | None, Some (Error_union u) when tag <> "Err" && tag <> "Ok" -> Some u
      | None, _ -> None
    in
    let constructor = match builtin_error with Some c -> Some c | None -> constructor ?roc_type environment p tag in
    let inner = if tag = "Err" then builtin else None in
    let inner_hint = if tag = "Err" then error_hint else None in
    let payloads = all (List.map (pattern ?builtin:inner ?error_hint:inner_hint environment) payloads) in
    let* constructor = constructor in
    let* payloads = payloads in
    match payloads with
    | [] -> Some constructor
    | _ -> Some (constructor ^ " (" ^ String.concat ", " payloads ^ ")"))
  | Character_pattern raw -> (
    match character_code raw with
    | Some code -> Some (Printf.sprintf "%d (* %s *)" code raw)
    | None -> refuse environment p Character_escape)
  | Integer_pattern raw -> (
    (* An integer type is an OCaml int (roc_builtins/), so its literal is the
       pattern, a negative one in parentheses; any other type (F64, Dec)
       has no rule, nor has a negative literal of an unsigned type, which
       Roc's checker never passes. *)
    match Option.bind p.span (Checked_types.pattern_type environment.types) with
    | Some (Named ("U64" | "I64")) when is_past_62_bits raw -> refuse environment p (Literal_past_62_bits raw)
    | Some (Named ("I32" | "I64")) when String.starts_with ~prefix:"-" raw -> Some ("(" ^ raw ^ ")")
    | Some (Named ("U8" | "U32" | "I32" | "U64" | "I64")) when not (String.starts_with ~prefix:"-" raw) -> Some raw
    | Some t -> refuse environment p (Literal_of_type t)
    | None -> refuse environment p Untyped_literal)
  | As_pattern { inner; name } ->
    (* `MapOf(_) as cell`: OCaml's own `as`, the name bound to the whole value. *)
    let inner_text = pattern ?expected ?builtin environment inner in
    let* ocaml, note = bound_name environment p name in
    let* inner_text = inner_text in
    Some (Printf.sprintf "(%s as %s%s)" inner_text note ocaml)
  | Record_pattern [] ->
    (* `Ok({})`: Roc's empty record is unit, `{}` written as OCaml's `()`. *)
    Some "()"
  | Record_pattern fields when pair_order environment (List.map fst fields) <> None ->
    let order = Option.get (pair_order environment (List.map fst fields)) in
    let* items = all (List.map (fun label -> pattern environment (List.assoc label fields)) order) in
    Some (parenthesized (String.concat ", " items))
  | Record_pattern fields -> (
    let checked = Option.bind p.span (Checked_types.pattern_type environment.types) in
    (* The pattern's own shape names its alias; when it names none (the
       checker prints the shape, and its field types agree with no one
       alias), a destructuring let's value names it (value_alias):
       `{ machine, values } = CollectionRules.iterated(...)` is an Iterated. *)
    let alias = match Option.bind checked (record_alias environment) with Some a -> Some a | None -> value_alias in
    let declared = Option.map (fun r -> r.ocaml_type) alias in
    let roc_type = match alias with Some r -> r.roc_name | None -> "" in
    (* The annotation's type, when the place gives one, is the precise one
       (a generic alias's arguments included); else the checker's alias. *)
    match (match expected with Some _ -> expected | None -> declared) with
    | None -> refuse environment p Pattern_parameter
    | Some _ when binds_grouped_field environment ~roc_type fields -> refuse environment p (Grouped_field roc_type)
    | Some ocaml_type ->
      let field (label, bound) =
        let* bound = pattern environment bound in
        Some (field_name environment ~roc_type label ^ " = " ^ bound)
      in
      (* The names this pattern binds to a declared record's fields, for error_hint. *)
      (match alias with
       | Some r ->
         List.iter
           (fun (label, (bound : pattern)) ->
             match bound.shape with
             | Binding _ -> environment.current_definition.field_binders <- (bound.id, (r.roc_name, label)) :: environment.current_definition.field_binders
             | _ -> ())
           fields
       | None -> ());
      let* fields = all (List.map field fields) in
      Some (Printf.sprintf "({ %s; _ } : %s)" (String.concat "; " fields) ocaml_type))
  | Tuple_pattern items ->
    let hints = match error_hint with Some (Hint_items hints) when List.length hints = List.length items -> hints | _ -> List.map (fun _ -> None) items in
    let* items = all (List.map2 (fun item error_hint -> pattern ?error_hint environment item) items hints) in
    Some (parenthesized (String.concat ", " items))
  | String_pattern raw -> (
    match decode_roc_text raw with Some text -> Some (Printf.sprintf "%S" text) | None -> refuse environment p String_escape)
  | Alternatives alternatives ->
    let* alternatives = all (List.map (pattern ?builtin environment) (alternatives_as_first alternatives)) in
    Some (parenthesized (String.concat " | " alternatives))
  | List_pattern items when environment.current_definition.nested_list_guards <> None && pattern_bindings p = [] -> (
    (* A list pattern inside a match branch's pattern that binds nothing
       (`ObjectLit([])`): OCaml can't match a list value in place, so it is
       a binder of its own, and the branch's guard matches its first items
       as match_patterns matches a whole scrutinee's. *)
    let state = environment.current_definition in
    state.nested_list_count <- state.nested_list_count + 1;
    let items_name = Provenance.generated (generated_name environment (Printf.sprintf "list_items_%d" state.nested_list_count)) in
    let* texts = all (List.map (pattern environment) items) in
    let guard =
      Printf.sprintf "(match Rlist.first_items %s %d with [%s] -> true | _ -> false)" items_name.read (List.length items + 1) (String.concat "; " texts)
    in
    state.nested_list_guards <- Option.map (fun guards -> guards @ [ guard ]) state.nested_list_guards;
    Some items_name.binder)
  | List_pattern _ -> refuse environment p List_pattern_place
  | Unread_pattern _ -> None

(* A match's list patterns, `[word, "length"]`: the one rule. A match whose
   branches are each a list pattern or `_` matches its scrutinee's first
   items as an OCaml list, each list pattern written as OCaml's
   `[word; "length"]`, which matches a list of exactly those items, as
   Roc's does. It reads one item more than the longest pattern holds
   (`Rlist.first_items parts 3` for `[word, "length"]`), so a longer list
   matches no list pattern, as in Roc, and a long list costs no more than a
   short one (never a whole `Rlist.to_list`). Alternatives of list patterns
   (`[Do(SetLocal(index))] | [Do(SetBoxed(index))]`) are a list pattern's
   branch too, each written so. A list pattern inside another pattern that
   binds nothing (`ObjectLit([])`) is a binder whose items the branch's
   guard matches the same way (`pattern`'s List_pattern rule). Any other
   list pattern, beside a branch of another pattern or binding names
   inside one, is refused (List_pattern_place). Gives the scrutinee's text
   as matched, and each branch's pattern with the guards its nested lists
   became. *)
let match_patterns ?builtin ?error_hint environment (branches : branch list) =
  let list_items (p : pattern) =
    match p.shape with
    | List_pattern items -> Some [ items ]
    | Alternatives (_ :: _ as alternatives) ->
      let each = List.map (fun (a : pattern) -> match a.shape with List_pattern items -> Some items | _ -> None) alternatives in
      if List.mem None each then None else Some (List.filter_map Fun.id each)
    | _ -> None
  in
  let list_match = List.exists (fun (b : branch) -> list_items b.pattern <> None) branches in
  let written_list items =
    let* items = all (List.map (pattern environment) items) in
    Some ("[" ^ String.concat "; " items ^ "]")
  in
  let branch_pattern (p : pattern) =
    let state = environment.current_definition in
    state.nested_list_guards <- Some [];
    let text =
      match (p.shape, list_items p) with
      | List_pattern items, _ when list_match -> written_list items
      | Alternatives alternatives, Some _ when list_match ->
        let written_alternative (a : pattern) = match a.shape with List_pattern items -> written_list items | _ -> None in
        let* written = all (List.map written_alternative (alternatives_as_first alternatives)) in
        Some ("(" ^ String.concat " | " written ^ ")")
      | Wildcard, _ -> Some "_"
      | _ when list_match -> refuse environment p List_pattern_place
      | _ -> pattern ?builtin ?error_hint environment p
    in
    let guards = Option.value state.nested_list_guards ~default:[] in
    state.nested_list_guards <- None;
    Option.map (fun text -> (text, guards)) text
  in
  let longest =
    List.fold_left
      (fun n (b : branch) -> match list_items b.pattern with Some lists -> List.fold_left (fun n items -> max n (List.length items)) n lists | None -> n)
      0 branches
  in
  let scrutinee text = if list_match then Printf.sprintf "(Rlist.first_items %s %d)" text (longest + 1) else text in
  (scrutinee, branch_pattern)

(* A branch's `when`: its nested lists' guards (match_patterns), then its
   own guard's text, if it has one; "" for neither. *)
let branch_guard (_, list_guards) (guard : string option option) =
  match (list_guards, guard) with
  | [], None -> Some ""
  | _, None -> Some (" when " ^ String.concat " && " list_guards)
  | [], Some g -> Option.map (fun g -> " when " ^ g) g
  | _, Some g -> Option.map (fun g -> " when " ^ String.concat " && " (list_guards @ [ parenthesized g ])) g

(* The node ids of an expression and everything inside it. *)
let rec node_ids (e : expression) =
  let inside =
    match e.shape with
    | Block statements -> List.concat_map (fun (s : statement) -> s.id :: List.concat_map node_ids (statement_parts s)) statements
    | _ -> List.concat_map node_ids (parts e)
  in
  e.id :: inside

(* Every assignment to a `var` inside an expression, by its Roc name. *)
let rec assignments (e : expression) =
  let inside = List.concat_map assignments (parts e) in
  match e.shape with Block statements -> List.concat_map statement_assignments statements | _ -> inside

and statement_assignments (s : statement) =
  let inside = List.concat_map assignments (statement_parts s) in
  match s.shape with Assign { variable; _ } -> variable :: inside | _ -> inside

(* Every `var` declared anywhere inside an expression. *)
let rec declared_inside (e : expression) =
  let inside = List.concat_map declared_inside (parts e) in
  match e.shape with
  | Block statements ->
    List.concat_map
      (fun (s : statement) ->
        (match s.shape with Var { variable; _ } -> [ variable ] | _ -> []) @ List.concat_map declared_inside (statement_parts s))
      statements
  | _ -> inside

(* Whether an expression reads the variable. *)
let reads variable (e : expression) =
  List.exists (fun (n : name) -> n.qualifier = None && n.base = variable) (Module_report.names_read e)

(* The modes of a block's `var`s that need no `ref` (see [var_mode]). *)
let var_modes ?(whiles = false) (statements : statement list) =
  begin
    let declared = List.filter_map (fun (s : statement) -> match s.shape with Var { variable; _ } -> Some variable | _ -> None) statements in
    let all_assignments = List.concat_map statement_assignments statements in
    let mode variable =
      let count = List.length (List.filter (( = ) variable) all_assignments) in
      let assigns_here statements =
        List.length
          (List.filter (fun (s : statement) -> match s.shape with Assign { variable = v; _ } -> v = variable | _ -> false) statements)
      in
      (* Walking the block in order: each assignment that is a statement of
         the block shadows; each `for` whose body assigns it only by its own
         statements (lets between, no `return` or `?`) folds, from the
         current value. Every assignment must be one of these. *)
      let in_loops =
        List.fold_left
          (fun total (s : statement) ->
            match s.shape with
            | For { body = { shape = Block loop_statements; _ } as loop_body; _ }
              when (not (needs_return loop_body))
                   (* A loop that assigns another outer var too folds neither: one
                      fold, one var. Vars the loop declares itself are its own. *)
                   && List.for_all
                        (fun v -> v = variable || List.mem v (declared_inside loop_body))
                        (List.concat_map statement_assignments loop_statements) ->
              total + assigns_here loop_statements
            (* In the result position a `while` is a tail-recursive local
               function (loops.ml): its carried vars are threaded through it. *)
            | While _ when whiles -> total + Loops.carried_assignments variable s
            | _ -> total)
          0 statements
      in
      if count = assigns_here statements then Some Shadowing
      else if count = assigns_here statements + in_loops then Some Fold
      else None
    in
    List.map (fun v -> (v, Option.value (mode v) ~default:Reference)) declared
  end

(* Whether a `while` statement in a result position goes on as a
   tail-recursive local function under the var modes [modes]: whether it
   carries a var (loops.ml). Faults.block_step asks it. *)
let loop_carries modes (s : statement) = Loops.carried ~threaded:(fun v -> List.assoc_opt v modes = Some Fold) s <> []

(* The var modes inside a block in a result position: its own, `while`s
   threading theirs, on top of [modes]. *)
let result_block_modes modes statements = var_modes ~whiles:true statements @ modes

(* The result positions of a function's body (Faults.result_positions),
   walked with the var modes `tail` walks it with. *)
let body_result_positions body = Faults.result_positions ~scope:[] ~enter:result_block_modes ~carries:loop_carries body

(* A method call's receiver type, by which it dispatches: a list alias
   (`Parser.Level`) dispatches as its list. *)
let method_receiver_type environment receiver =
  match value_type environment receiver with
  | Some (Named q) -> (
    match List.find_opt (fun (d : Equality.declared) -> d.qualified = q) environment.equality_declared with
    | Some { declaration = { definition = { shape = Type_apply { constructor = "List"; arguments = [ item ] }; _ }; _ }; module_name; _ } ->
      let item_type = checked_of_written ~module_name item in
      Option.map (fun it -> Applied { constructor = "List"; arguments = [ it ] }) item_type
    | _ -> Some (Named q))
  | other -> other

(* The Roc builtin a method call names, `List.map` for `items.map(f)`, by
   its receiver's type; none for anything else (totality.ml's allow-list
   is keyed by it). *)
let method_builtin environment (e : expression) =
  match e.shape with
  | Method_call { receiver; method_name; _ } -> (
    match method_receiver_type environment receiver with
    | Some (Applied { constructor = roc_type; _ } | Named roc_type) when library_module roc_type <> None -> Some (roc_type ^ "." ^ method_name)
    | _ -> None)
  | _ -> None

(* The number library a `+` adds with, by its left operand's type, as the
   Binary case reads it (counts.ml asks it). *)
let addition_library environment (e : expression) =
  match e.shape with
  | Binary { operator = Plus; left; _ } -> (
    match value_type environment left with Some (Named t) -> number_module t | _ -> None)
  | _ -> None

(* Whether [e] is a count addition counts.ml writes as OCaml's `+`. *)
let is_native_count_addition environment (e : expression) = Counts.native environment.counts ~module_name:environment.module_name e

(* What totality.ml needs of the types: a method call's builtin, and the
   equality an `==` on [left]'s type uses (as the Binary case below
   translates it). *)
let totality_typed environment =
  let equality (left : expression) : Totality.equality =
    match value_type environment left with
    | Some (Named ("Str" | "Bool" | "Dec")) -> Primitive
    | Some (Named t) when number_module t <> None -> Primitive
    | Some (Named t) when String.contains t '.' && nominal_function environment t "is_eq" <> None -> Calls { qualifier = Some t; base = "is_eq" }
    | _ -> Unknown
  in
  { Totality.method_builtin = method_builtin environment; equality; native_addition = is_native_count_addition environment }

(* Roc evaluates operands left to right, and OCaml's arguments right to
   left: the operands Totality.operand_binding_flags names (two or more that
   may raise, or all where one assigns an outer var) are bound first, in
   source order, so the first failure and every effect are Roc's. The texts
   come back with those operands named. *)
let in_source_order environment (operands : expression list) texts =
  let to_bind = Totality.operand_binding_flags environment.totality ~typed:(totality_typed environment) operands in
  if not (List.mem true to_bind) then ("", texts)
  else
    let bound =
      List.mapi
        (fun i (bind, text) ->
          if bind then
            let name = Provenance.generated (generated_name environment (Printf.sprintf "evaluated_%d" (i + 1))) in
            (Some (text, name.binder), name.read)
          else (None, text))
        (List.combine to_bind texts)
    in
    let lets = List.filter_map (fun (b, _) -> Option.map (fun (text, binder) -> Printf.sprintf "let %s = %s in\n" binder text) b) bound in
    (String.concat "" lets, List.map snd bound)

(* [body] after the source-order lets, parenthesized when there are any. *)
let with_lets lets body = if lets = "" then body else "(" ^ lets ^ body ^ ")"

(* The raising form's raise of a fault (faults.ml). *)
let fault_raise_text error = parenthesized (Printf.sprintf "%s (Fault %s)" (Provenance.stdlib "raise") (parenthesized error))

(* The raising form's read of a Try that stays a result: its value, or its
   Err raised as Fault, through the `or_fault` the module declares beside
   its exception (`fault_preamble`), as the hand parser does. *)
let fault_or_value environment text =
  Printf.sprintf "(%s %s)" (Provenance.emit ~provenance:(Module_value (environment.module_name ^ ".or_fault")) "or_fault") (parenthesized text)

(* A written union's tags: in place, or its declared union's; none for any
   other type. *)
let written_union_tags environment (t : type_expression) =
  match t.shape with
  | Type_tag_union tags -> Some tags
  | Type_name n -> (
    let qualified = Equality.qualify ~module_name:environment.module_name n in
    match List.find_opt (fun (d : Equality.declared) -> d.qualified = qualified) environment.equality_declared with
    | Some d -> Equality.tags_of d
    | None -> None)
  | _ -> None

(* An OCaml type for a Roc type annotation. *)
let rec type_text environment (t : type_expression) : string option =
  let refuse = refuse environment t in
  match t.shape with
  | Type_name ("U8" | "U32" | "U64" | "I64") -> Some "int"
  | Type_name "F64" -> Some "float"
  | Type_name "Str" -> Some "Rstr.t"
  | Type_name "Bool" -> Some "bool"
  | Type_name name -> (
    match String.rindex_opt name '.' with
    | Some at ->
      let qualifier = String.sub name 0 at and base = String.sub name (at + 1) (String.length name - at - 1) in
      let local = Names.type_name environment.names base in
      Some (if qualifier = environment.module_name then local else Names.ocaml_module environment.names qualifier ^ "." ^ local)
    | None -> refuse (Unknown_type name))
  | Type_variable name -> Some ("'" ^ name)
  | Type_apply { constructor = "Box"; arguments = [ boxed ] } ->
    (* Box is nothing in OCaml, whose values are boxed already (docs/PLAN.md). *)
    type_text environment boxed
  | Type_apply { constructor = "List"; arguments = [ item ] } ->
    let* item = type_text environment item in
    Some (item ^ " Rlist.t")
  | Type_apply { constructor = "Dict"; arguments = [ key; value ] } when is_compare_key environment key ->
    (* The library's Dict is ordered by OCaml's compare, so its keys are
       those compare tells apart as Roc's == does (docs/builtins.md). *)
    let key = type_text environment key and value = type_text environment value in
    let* key = key in
    let* value = value in
    Some ("(" ^ key ^ ", " ^ value ^ ") Rdict.t")
  | Type_apply { constructor = "Set"; arguments = [ ({ shape = Type_name ("Str" | "U8" | "U32" | "U64" | "I64"); _ } as item) ] } ->
    (* The library's Set holds what OCaml's compare tells apart as Roc's == does (docs/builtins.md). *)
    let* item = type_text environment item in
    Some (item ^ " Rset.t")
  | Type_apply { constructor = "Try"; arguments = [ ok; error ] } when Options.is_optional_error environment.options (written_union_tags environment error) ->
    (* A Try whose error is one bare tag is an option (options.ml). *)
    let* ok = type_text environment ok in
    Some (ok ^ " option")
  | Type_apply { constructor = "Try"; arguments = [ ok; error ] } ->
    let ok = type_text environment ok and error = type_text environment error in
    let* ok = ok in
    let* error = error in
    Some (Printf.sprintf "(%s, %s) result" ok error)
  | Type_apply { constructor; arguments } when String.contains constructor '.' -> (
    (* A generic alias, ours or another module's: `At(Str)` is `Rstr.t at`. *)
    let at = String.rindex constructor '.' in
    let qualifier = String.sub constructor 0 at
    and base = String.sub constructor (at + 1) (String.length constructor - at - 1) in
    let local = Names.type_name environment.names base in
    let path = if qualifier = environment.module_name then local else Names.ocaml_module environment.names qualifier ^ "." ^ local in
    let* arguments = all (List.map (type_text environment) arguments) in
    match arguments with
    | [ one ] -> Some (one ^ " " ^ path)
    | many -> Some ("(" ^ String.concat ", " many ^ ") " ^ path))
  | Type_apply { constructor; _ } -> refuse (Unknown_type constructor)
  | Type_function { parameters; result } ->
    let* parameters = all (List.map (type_text environment) parameters) in
    let* result = type_text environment result in
    Some (parenthesized (String.concat " -> " (parameters @ [ result ])))
  | Type_record [] -> Some "unit"
  | Type_record fields ->
    let* fields =
      all
        (List.map
           (fun f ->
             Option.map
               (fun ty -> fst (Names.value environment.names f.field_name) ^ " : " ^ ty)
               (type_text environment f.field_type))
           fields)
    in
    Some ("{ " ^ String.concat "; " fields ^ " }")
  | Type_tag_union tags ->
    let tags_node = t in
    let tag (t : tag_type) =
      (* A declared tag may not be spelled as Try's or as generated code's. *)
      let name =
        if List.mem t.tag_name Names.reserved_constructors && not (Names.is_renamed environment.names t.tag_name) then
          refuse_here environment tags_node (Reserved_name t.tag_name)
        else Some (Names.constructor environment.names t.tag_name)
      in
      match t.payload_types with
      | [] -> name
      | payloads ->
        let payloads = all (List.map (type_text environment) payloads) in
        let* name = name in
        let* payloads = payloads in
        Some (name ^ " of " ^ String.concat " * " payloads)
    in
    let* tags = all (List.map tag tags) in
    Some (String.concat " | " tags)
  | Type_tuple items ->
    (* Roc's tuple is OCaml's, parenthesized so it can be an argument
       (`(Rstr.t * shape) Rlist.t`). A record or union written inside one
       is named by no pass, and OCaml has no inline form of it there. *)
    let item (i : type_expression) =
      match i.shape with
      | Type_record (_ :: _) | Type_tag_union _ -> refuse_here environment i Anonymous_type_in_tuple
      | _ -> type_text environment i
    in
    let* items = all (List.map item items) in
    Some ("(" ^ String.concat " * " items ^ ")")
  | Unread_type _ -> None

(* Whether [scrutinee] is a value List.replace took out of its list, its
   `prev` (`taken.prev`, `taken` of List.replace's record). *)
let takes_out environment (scrutinee : expression) =
  match scrutinee.shape with
  | Field_access { record; field = "prev" } -> (match value_type environment record with Some (Record { fields = [ ("list", _); ("prev", _) ]; _ }) -> true | _ -> false)
  | _ -> false

(* Every binder a pattern binds, by node id. *)
let rec pattern_binders (p : pattern) =
  match p.shape with
  | Binding _ -> [ p.id ]
  | As_pattern { inner; _ } -> p.id :: pattern_binders inner
  | Tag_pattern { payloads = items; _ } | Tuple_pattern items | List_pattern items | Alternatives items -> List.concat_map pattern_binders items
  | Record_pattern fields -> List.concat_map (fun (_, bound) -> pattern_binders bound) fields
  | Wildcard | Character_pattern _ | String_pattern _ | Integer_pattern _ | Unread_pattern _ -> []

(* Whether a Str.concat's first operand is a value taken out of its list
   (taken_out_binders), read where it was bound: Roc grows it in place. *)
let grows_taken_out environment (arguments : expression list) =
  match arguments with
  | { shape = Variable { qualifier = None; base }; id; _ } :: _ -> (
    match List.assoc_opt (id, base) environment.current_definition.roc_reads with
    | Some (Some binder) -> List.mem binder environment.current_definition.taken_out_binders
    | _ -> false)
  | _ -> false

(* A let of a match on a taken-out value binds its name to it
   (`so_far = match taken.prev { Text(text) => text ... }`). *)
let note_taken_out environment (s : statement) =
  match s.shape with
  | Let { pattern = { shape = Binding _; id; _ }; bound = { shape = Match { scrutinee; _ }; _ } } when takes_out environment scrutinee ->
    environment.current_definition.taken_out_binders <- id :: environment.current_definition.taken_out_binders
  | _ -> ()

let rec expression environment (e : expression) : string option =
  let read = expression environment in
  (* A refusal still walks the construct's parts, so every refusal inside
     it is reported too. *)
  let refuse kind =
    List.iter (fun part -> ignore (read part)) (parts e);
    refuse environment e kind
  in
  (* For a construct whose parts were read already. *)
  let refuse_after_parts kind = refuse_here environment e kind in
  match e.shape with
  | Integer raw -> (
    match checked_type environment e with
    | Some (Named ("U64" | "I64")) when is_past_62_bits raw -> refuse (Literal_past_62_bits raw)
    | Some (Named ("U8" | "U32" | "I32" | "U64" | "I64")) -> Some raw
    | Some (Named "Dec") when is_past_62_bits raw -> refuse (Literal_past_62_bits raw)
    | Some (Named "Dec") ->
      (* A number Roc defaults to Dec is an int while every use is a whole
         literal, `+`, `-` or a comparison; any other use is refused there. *)
      Some (marker environment "dec-as-int" e "Roc's Dec default, used only as a whole number" ^ raw)
    | Some (Named "F64") -> Some (raw ^ ".")
    | Some other -> refuse (Literal_of_type other)
    | None -> refuse Untyped_literal)
  | Fraction raw -> (
    match checked_type environment e with
    | Some (Named "F64") -> Some raw
    | Some other -> refuse (Literal_of_type other)
    | None -> refuse Untyped_literal)
  | Character raw -> (
    match character_code raw with
    | Some code -> Some (Printf.sprintf "%d (* %s *)" code raw)
    | None -> refuse Character_escape)
  | String_literal [ Text raw ] | String_literal [ Text raw; Text "" ] -> (
    match decode_roc_text raw with Some text -> Some (Printf.sprintf "%S" text) | None -> refuse String_escape)
  | String_literal pieces ->
    (* `"a${x}b"` is `"a" ^ x ^ "b"`; each interpolated value must be a Str. *)
    let piece = function
      | Text "" -> Some None
      | Text raw -> (
        match decode_roc_text raw with
        | Some text -> Some (Some (Printf.sprintf "%S" text))
        | None -> refuse_after_parts String_escape)
      | Interpolation value -> (
        match value_type environment value with
        | Some (Named "Str") ->
          let* text = read value in
          Some (Some (parenthesized text))
        | other ->
          ignore (read value);
          refuse_after_parts (Interpolation_of_type other))
    in
    let read_pieces = List.map piece pieces in
    if List.mem None read_pieces then None
    else
      (* `^` evaluates right to left: the interpolated values go through
         in_source_order, then back into their places. *)
      let read_pieces = List.map Option.get read_pieces in
      let values = List.filter_map (function Interpolation v -> Some v | Text _ -> None) pieces in
      let value_texts =
        List.filter_map (fun (p, r) -> match p with Interpolation _ -> r | Text _ -> None) (List.combine pieces read_pieces)
      in
      let lets, value_texts = in_source_order environment values value_texts in
      let rec placed pieces read_pieces value_texts =
        match (pieces, read_pieces, value_texts) with
        | Interpolation _ :: pieces, _ :: read_pieces, v :: value_texts -> v :: placed pieces read_pieces value_texts
        | Text _ :: pieces, r :: read_pieces, _ -> Option.to_list r @ placed pieces read_pieces value_texts
        | _ -> []
      in
      (match placed pieces read_pieces value_texts with
       | [] -> Some "\"\""
       | texts -> Some (with_lets lets (parenthesized (String.concat " ^ " texts))))
  | Variable { qualifier = None; _ } when List.mem_assoc e.id environment.current_definition.generated_reads ->
    (* A generated name read through a node of the emitter's own (keyed by
       its synthetic id, so no Roc read can take its label). *)
    Some (List.assoc e.id environment.current_definition.generated_reads)
  | Variable { qualifier = None; base } ->
    let provenance = read_provenance environment e base in
    if is_var base then
      Some
        ((match List.assoc_opt base environment.current_definition.var_modes with Some (Shadowing | Fold) -> "" | _ -> "!")
        ^ Provenance.emit ~provenance (var_name environment base))
    else Some (Provenance.emit ~provenance (fst (Names.value environment.names base)))
  | Variable { qualifier = Some q; base } when q = environment.module_name ->
    Some (Provenance.emit ~provenance:(Module_value (q ^ "." ^ base)) (function_name environment ~module_name:q base))
  | Variable { qualifier = Some q; base } when String.contains q '.' -> (
    (* A nominal type's function, `Ast.Expression.is_eq`: its name is in names.txt. *)
    match nominal_function environment q base with
    | Some text -> Some (Provenance.emit ~provenance:(Module_value (q ^ "." ^ base)) text)
    | None -> refuse Nominal_function)
  | Variable { qualifier = Some q; base } -> (
    match library_module q with
    | Some library -> Some (library ^ "." ^ base)
    | None -> Some (Provenance.emit ~provenance:(Module_value (q ^ "." ^ base)) (Names.ocaml_module environment.names q ^ "." ^ function_name environment ~module_name:q base)))
  | Tag "True" -> Some "true"
  | Tag "False" -> Some "false"
  | Tag tag ->
    let roc_type = expression_union environment e in
    let* text = constructor ?roc_type environment e tag in
    Some (ascribed environment ~roc_type tag text)
  | Call { callee = { shape = Tag tag; _ }; arguments = [ { shape = Record { base; fields }; _ } ] }
    when Options.inline_record_build e <> None ->
    (* A tag whose one payload is a record is OCaml's inline record; an
       update's base (`Iteration({ ..walk, next })`, walk the payload a
       pattern bound) is `{ walk with ... }`, which OCaml allows inside
       the constructor. *)
    (* The payload's fields take its alias's names, as matching does. *)
    let roc_type =
      match List.hd (match e.shape with Call { arguments; _ } -> arguments | _ -> []) with
      | payload -> (
        match Option.bind (checked_type environment payload) (record_alias environment) with Some r -> r.roc_name | None -> "")
    in
    let base_text = Option.map read base in
    let values = all (List.map (fun f -> read f.value) fields) in
    let* constructor = constructor ?roc_type:(expression_union environment e) environment e tag in
    let* values = values in
    let lets, values = in_source_order environment (List.map (fun f -> f.value) fields) values in
    let fields = List.map2 (fun f v -> field_name environment ~roc_type f.label ^ " = " ^ v) fields values in
    (match base_text with
     | None -> Some (with_lets lets (Printf.sprintf "(%s { %s })" constructor (String.concat "; " fields)))
     | Some base_text ->
       let* base_text = base_text in
       Some (with_lets lets (Printf.sprintf "(%s { %s with %s })" constructor base_text (String.concat "; " fields))))
  | Call { callee = { shape = Tag ("Ok" | "Err" as tag); _ }; arguments }
    when Options.is_optional_result environment.options (checked_type environment e) ->
    (* A result whose error is one bare tag is an option (options.ml): Ok x
       is Some x, Err Tag is None. *)
    if tag = "Err" then Some "None"
    else
      let* texts = all (List.map read arguments) in
      Some ("Some (" ^ String.concat ", " texts ^ ")")
  | Call { callee = { shape = Tag tag; _ }; arguments } ->
    let texts = all (List.map read arguments) in
    let roc_type = expression_union environment e in
    let* constructor = constructor ?roc_type environment e tag in
    let* texts = texts in
    let lets, texts = in_source_order environment arguments texts in
    Some (with_lets lets (ascribed environment ~roc_type tag (constructor ^ " (" ^ String.concat ", " texts ^ ")")))
  | Call { callee = { shape = Variable { qualifier = Some "Box"; base = "box" | "unbox" }; _ }; arguments = [ boxed ] } ->
    (* Box is nothing in OCaml (docs/PLAN.md), so boxing is the value itself. *)
    read boxed
  | Call { callee = { shape = Variable name; _ } as callee; arguments }
    when match Named_arguments.at_call environment.named_arguments name with
         | Some index -> (match List.nth_opt arguments index with Some { shape = Record { base = None; _ }; _ } -> true | _ -> false)
         | None -> false ->
    (* A record of named arguments (named_arguments.ml): its fields are
       labelled arguments, every operand in source order. *)
    let index = Option.get (Named_arguments.at_call environment.named_arguments name) in
    let record = List.nth arguments index in
    let fields = match record.shape with Record { fields; _ } -> fields | _ -> [] in
    let roc_type = match Option.bind (checked_type environment record) (record_alias environment) with Some r -> r.roc_name | None -> "" in
    let before = List.filteri (fun i _ -> i < index) arguments and after = List.filteri (fun i _ -> i > index) arguments in
    let operands = before @ List.map (fun (f : field_value) -> f.value) fields @ after in
    let callee = read callee in
    let texts = all (List.map read operands) in
    let* callee = callee in
    let* texts = texts in
    let lets, texts = in_source_order environment operands texts in
    let n_before = List.length before and n_fields = List.length fields in
    let words =
      List.mapi
        (fun i text ->
          if i >= n_before && i < n_before + n_fields then
            "~" ^ field_name environment ~roc_type (List.nth fields (i - n_before)).label ^ ":" ^ parenthesized text
          else parenthesized text)
        texts
    in
    Some (with_lets lets (parenthesized (String.concat " " (callee :: words))))
  | Call { callee = { shape = Variable { qualifier = Some "List"; base = "sum" }; _ }; arguments = [ list ] } -> (
    (* `List.sum(xs)`, as `xs.sum()`: by the items' own plus (summed_items). *)
    let list_type = method_receiver_type environment list in
    match sum_arguments list_type with
    | None -> refuse (No_item_sum list_type)
    | Some extra ->
      let* text = read list in
      Some (parenthesized (String.concat " " (("Rlist.sum" :: extra) @ [ parenthesized text ]))))
  | Call { callee = { shape = Variable name; _ } as callee; arguments } ->
    let note = unit_as_data environment e arguments ^
      if environment.loop_depth > 0 && name.qualifier = Some "List" && name.base = "concat" then
        marker environment "append-in-loop" e "a list grown inside a loop"
      else if name.qualifier = Some "Str" && name.base = "concat" && grows_taken_out environment arguments then
        (* Roc grows the Str it took out of its list in place; OCaml's `^`
           copies it whole, so `s += e` a piece at a time is quadratic. The
           Str is Heap.Value's Text payload, not a record field, so the
           builder rule (string_builders.ml) can't take it: lane 6 decides. *)
        marker environment "quadratic-string-build" e "a Str taken out of a list and grown, copied whole here (Heap.Value's Text payload; the builder rule takes record fields only)"
      else ""
    in
    let callee_text = read callee in
    let texts = all (List.mapi (argument environment name) arguments) in
    let* callee = callee_text in
    let* texts = texts in
    let lets, texts = in_source_order environment arguments texts in
    Some (note ^ with_lets lets (parenthesized (String.concat " " (callee :: List.map parenthesized texts))))
  | Call _ -> refuse Computed_call
  | Method_call { receiver; method_name; arguments } -> (
    let receiver_type = method_receiver_type environment receiver in
    match Option.bind receiver_type receiver_module with
    | None when receiver_type = Some (Named "Dec") && List.mem_assoc method_name dec_methods && List.length arguments = snd (List.assoc method_name dec_methods) ->
      (* A Dec used as a whole number (the `dec-as-int` rule of literals and
         operators): its saturating step is I64's checked one, the same
         for every value both hold, a crash past 63 bits where Dec goes on. *)
      let operands = receiver :: arguments in
      let* texts = all (List.map read operands) in
      let lets, texts = in_source_order environment operands texts in
      Some
        (marker environment "dec-as-int" e "Roc's Dec default, used only as a whole number; Roc saturates where this crashes past 63 bits"
        ^ with_lets lets (parenthesized (String.concat " " (("I64." ^ fst (List.assoc method_name dec_methods)) :: List.map parenthesized texts))))
    | None -> refuse (match receiver_type with Some t -> Method_on_type t | None -> Method_call)
    | Some "Rbox" when (method_name = "box" || method_name = "unbox") && arguments = [] ->
      (* Box is nothing in OCaml (docs/PLAN.md). *)
      read receiver
    | Some library -> (
      let note =
        if environment.loop_depth > 0 && library = "Rlist" && (method_name = "append" || method_name = "concat") then
          marker environment "append-in-loop" e "a list grown inside a loop"
        else ""
      in
      let note = note ^ unit_as_data environment e arguments in
      let call ?(operands = []) extra texts =
        let lets, texts = if operands = [] then ("", texts) else in_source_order environment operands texts in
        Some
          (note
          ^ with_lets lets
              (parenthesized (String.concat " " ((library ^ "." ^ method_name) :: extra @ List.map parenthesized texts))))
      in
      match (method_name, arguments) with
      | "sublist", [ { shape = Record { base = None; fields }; _ } ] -> (
        (* sublist's one argument is the record `{ start, len }`, which
           Rlist.sublist takes as labels. *)
        let start = List.find_opt (fun f -> f.label = "start") fields
        and len = List.find_opt (fun f -> f.label = "len") fields in
        match (start, len) with
        | Some _, Some _ when List.length fields = 2 ->
          (* The receiver, then the fields in the literal's own order (`len`
             may come first), as any call's operands. Roc evaluates them
             so (docs/GATES.md, a probe under the pinned Roc). *)
          let operands = receiver :: List.map (fun f -> f.value) fields in
          let* texts = all (List.map read operands) in
          let lets, texts = in_source_order environment operands texts in
          let labelled = List.map2 (fun label text -> label ^ parenthesized text) ("" :: List.map (fun f -> "~" ^ f.label ^ ":") fields) texts in
          Some (note ^ with_lets lets (parenthesized (String.concat " " ((library ^ "." ^ method_name) :: labelled))))
        | _ -> refuse (Unknown_method { library; method_name }))
      | "sublist", _ -> refuse (Unknown_method { library; method_name })
      | ("contains" | "starts_with"), _ when library = "Rlist" -> (
        let item_derived = function
          | Applied { constructor = "List"; arguments = [ item ] } -> derived_equality environment item
          | _ -> None
        in
        match (match Option.bind receiver_type item_equality with Some e -> Some e | None -> Option.bind receiver_type item_derived) with
        | None -> refuse (No_item_equality receiver_type)
        | Some equality ->
          let* texts = all (List.map read (receiver :: arguments)) in
          call ~operands:(receiver :: arguments) [ "~eq:" ^ equality ] texts)
      | "sort_with", [ compare ] when library = "Rlist" -> (
        (* Roc's comparator answers `[Before, Same, After]`, a union each
           module names for itself (Edits.order_of_result); Rlist.sort_with
           is told which of its constructors are Before and Same, spelled
           as any tag of that union is. *)
        (* Several modules name the union's shape, so it is the one the
           comparator's own module names (a function's qualifier, else
           this module), or the run's one union of that shape. *)
        let owner_module = match compare.shape with Variable { qualifier = Some q; _ } -> q | _ -> environment.module_name in
        let owned_by_module result =
          Equality.resolve (List.filter (fun (d : Equality.declared) -> d.module_name = owner_module) environment.equality_declared) result
        in
        let union_of_result = function
          | Function { result; _ } -> (match owned_by_module result with Some q -> Some q | None -> union_of environment (Some result))
          | _ -> None
        in
        match Option.bind (value_type environment compare) union_of_result with
        | None -> refuse (Unknown_method { library; method_name })
        | Some roc_type ->
          let* before = constructor ~roc_type environment compare "Before" in
          let* same = constructor ~roc_type environment compare "Same" in
          let* texts = all (List.map read (receiver :: arguments)) in
          call ~operands:(receiver :: arguments) [ "~before:" ^ before; "~same:" ^ same ] texts)
      | "sum", [] when library = "Rlist" -> (
        (* By the items' own plus (summed_items). *)
        match sum_arguments receiver_type with
        | None -> refuse (No_item_sum receiver_type)
        | Some extra ->
          let* texts = all [ read receiver ] in
          call ~operands:[ receiver ] extra texts)
      | "append", [ item ] -> (
        (* The item takes the list's item type, repacked if Roc let a same-shaped record stand. *)
        let* texts = all (List.map read [ receiver; item ]) in
        match receiver_type with
        | Some (Applied { constructor = "List"; arguments = [ expected ] }) ->
          let texts = [ List.nth texts 0; repacked environment ~value:item ~expected (List.nth texts 1) ] in
          call ~operands:[ receiver; item ] [] texts
        | _ -> call ~operands:[ receiver; item ] [] texts)
      | _ ->
        let* texts = all (List.map read (receiver :: arguments)) in
        call ~operands:(receiver :: arguments) [] texts))
  | Field_access { record; field } -> (
    match value_type environment record with
    | None -> refuse Field_read
    | Some checked -> (
      match record_alias environment checked with
      | None -> refuse (Anonymous_record checked)
      | Some { ocaml_type; own; roc_name } ->
        let* text = read record in
        let receiver =
          if field_is_shared environment field || not own then Printf.sprintf "(%s : %s)" text ocaml_type
          else parenthesized text
        in
        (* A cut-over record may hold the field inside another (port/cut_over_shapes.txt). *)
        match Cut_over_shapes.group_holding environment.cut_over_shapes ~holder:roc_name field with
        | Some g -> Some (receiver ^ "." ^ g.field ^ "." ^ field_name environment ~roc_type:g.field_type field)
        | None ->
          let text = receiver ^ "." ^ field_name environment ~roc_type:roc_name field in
          (* A string builder's final read is its text; an append's base stays the builder. *)
          match String_builders.role environment.builders ~roc_type:roc_name ~field with
          | String_builders.Builder when not (String_builders.is_base environment.builders ~module_name:environment.module_name e) ->
            Some (parenthesized ("Rbuilder.contents " ^ parenthesized text))
          | _ -> Some text))
  | Binary { operator = (And | Or) as operator; left; right } ->
    let left = read left and right = read right in
    let* left = left in
    let* right = right in
    Some (parenthesized (parenthesized left ^ (if operator = And then " && " else " || ") ^ parenthesized right))
  | Binary { operator = (Equal | Not_equal) as operator; left = { shape = Tuple lefts; _ }; right = { shape = Tuple rights; _ } }
    when List.length lefts = List.length rights ->
    (* Tuples are equal when each pair of items is, by the items' types.
       Roc evaluates every item, left tuple first, before it compares; the
       pairs' `&&` would skip the items after the first unequal pair. So
       each item that may raise (or every item, where one assigns an outer
       var) is bound first, in source order, and compared by its name: a
       variable with the item's span, so its type is the item's. *)
    let items = lefts @ rights in
    let bound = Totality.tuple_item_binding_flags environment.totality ~typed:(totality_typed environment) items in
    let item_names =
      List.mapi
        (fun i b ->
          if b then
            let spelling = generated_name environment (Printf.sprintf "tuple_item_%d" (i + 1)) in
            Some (spelling, Provenance.generated spelling)
          else None)
        bound
    in
    let item_name i = fst (Option.get (List.nth item_names i)) in
    let item_binder i = (snd (Option.get (List.nth item_names i))).Provenance.binder in
    let saved_reads = environment.current_definition.generated_reads in
    let named =
      (* The name takes the span of the item inside any parentheses, which
         the checker gives no type of their own, and a synthetic id. *)
      let rec unparenthesized (item : expression) = match item.shape with Parenthesized inner -> unparenthesized inner | _ -> item in
      List.mapi
        (fun i (item : expression) ->
          if List.nth bound i then begin
            let id = synthetic_node_id () in
            let g = snd (Option.get (List.nth item_names i)) in
            environment.current_definition.generated_reads <- (id, g.Provenance.read) :: environment.current_definition.generated_reads;
            { (unparenthesized item) with id; shape = Variable { qualifier = None; base = item_name i } }
          end
          else item)
        items
    in
    let* lets =
      all (List.concat (List.mapi (fun i (b, item) -> if b then [ Option.map (Printf.sprintf "let %s = %s in\n" (item_binder i)) (read item) ] else []) (List.combine bound items)))
    in
    let count = List.length lefts in
    let lefts = List.filteri (fun i _ -> i < count) named and rights = List.filteri (fun i _ -> i >= count) named in
    let pair l r = read { e with span = None; shape = Binary { operator = Equal; left = l; right = r } } in
    let pairs = all (List.map2 pair lefts rights) in
    environment.current_definition.generated_reads <- saved_reads;
    let* pairs = pairs in
    let all_equal = parenthesized (String.concat " && " pairs) in
    Some (with_lets (String.concat "" lets) (if operator = Not_equal then parenthesized (Provenance.stdlib "not" ^ " " ^ all_equal) else all_equal))
  | Binary { operator = Default_on_error; left; right } ->
    let left = read left and right = read right in
    let* left = left in
    let* right = right in
    let value = Provenance.generated "value" in
    Some
      (marker environment "default-on-missing" e "an Err replaced by a default"
      ^ Printf.sprintf "(match %s with Ok %s -> %s | Error _ -> %s)" left value.binder value.read right)
  | Binary { operator; left; right } -> (
    let operand_type = value_type environment left in
    let left_text = read left and right_text = read right in
    let function_name =
      match operator with
      | Equal | Not_equal -> "is_eq"
      | Less -> "is_lt"
      | Less_or_equal -> "is_lte"
      | Greater -> "is_gt"
      | Greater_or_equal -> "is_gte"
      | Plus -> "plus"
      | Minus -> "minus"
      | Times -> "times"
      | Divide -> "div_by"
      | Divide_truncated -> "div_trunc_by"
      | And | Or | Default_on_error -> "unreachable"
    in
    let library =
      match (operand_type, operator) with
      | Some (Named t), _ when number_module t <> None -> number_module t
      | Some (Named "Str"), (Equal | Not_equal) -> Some "Rstr"
      (* Bool's `==` is Stdlib's `Bool.equal`, as a derived equality's Bool part is. *)
      | Some (Named "Bool"), (Equal | Not_equal) -> Some "Bool"
      | Some (Named "Dec"), (Plus | Minus | Equal | Not_equal | Less | Less_or_equal | Greater | Greater_or_equal) -> Some "I64"
      | _ -> None
    in
    (* `==` on a nominal type is its own is_eq. *)
    let nominal_equality =
      match (operand_type, operator) with
      | Some (Named t), (Equal | Not_equal) when String.contains t '.' -> nominal_function environment t "is_eq"
      | _ -> None
    in
    match (library, nominal_equality) with
    | None, Some is_eq -> (
      let* left_text = left_text in
      let* right_text = right_text in
      let is_eq =
        match operand_type with
        (* This module's (`expression_is_eq`) or another's, a cut-over module's
           hand-written one included (`Lexer.token_kind_is_eq`). *)
        | Some (Named t) -> Provenance.emit ~provenance:(Module_value (t ^ ".is_eq")) is_eq
        | _ -> is_eq
      in
      let lets, texts = in_source_order environment [ left; right ] [ left_text; right_text ] in
      let call = Printf.sprintf "%s %s %s" is_eq (parenthesized (List.nth texts 0)) (parenthesized (List.nth texts 1)) in
      Some (with_lets lets (if operator = Not_equal then Provenance.stdlib "not" ^ " (" ^ call ^ ")" else parenthesized call)))
    | None, None -> (
      let equality =
        match operand_type with
        | Some t when is_plain_try t -> Some Equality.structural_equality
        (* Two lists of a library type's items (`List(U8)`): Rlist.equal by the
           items' own is_eq, as a derived equality compares a list field. *)
        | Some t when item_equality t <> None -> Some ("(Rlist.equal ~eq:" ^ Option.get (item_equality t) ^ ")")
        | _ -> Option.bind operand_type (derived_equality environment)
      in
      match (operator, equality) with
      | (Equal | Not_equal), Some is_eq when is_eq = Equality.structural_equality ->
        (* `=` decides (Equality.decide_structural): written infix. *)
        let* left_text = left_text in
        let* right_text = right_text in
        let lets, texts = in_source_order environment [ left; right ] [ left_text; right_text ] in
        let infix = if operator = Not_equal then "<>" else "=" in
        Some (with_lets lets (Printf.sprintf "(%s %s %s)" (parenthesized (List.nth texts 0)) infix (parenthesized (List.nth texts 1))))
      | (Equal | Not_equal), Some is_eq ->
        let* left_text = left_text in
        let* right_text = right_text in
        let lets, texts = in_source_order environment [ left; right ] [ left_text; right_text ] in
        let call = Printf.sprintf "%s %s %s" is_eq (parenthesized (List.nth texts 0)) (parenthesized (List.nth texts 1)) in
        Some (with_lets lets (if operator = Not_equal then Provenance.stdlib "not" ^ " (" ^ call ^ ")" else parenthesized call))
      | _ -> refuse_after_parts (Operator_on_type operand_type))
    | Some library, _ ->
      let* left_text = left_text in
      let* right_text = right_text in
      let note =
        if library = "U64" && operator = Minus then marker environment "checked-u64-sub" e "crashes below 0, as Roc does"
        else ""
      in
      let lets, texts = in_source_order environment [ left; right ] [ left_text; right_text ] in
      let call =
        if is_native_count_addition environment e then
          (* A count addition (counts.ml): OCaml's `+`, exact below 2^62. *)
          Printf.sprintf "%s + %s" (parenthesized (List.nth texts 0)) (parenthesized (List.nth texts 1))
        else
          let function_name = if library = "Bool" then "equal" else function_name in
          Printf.sprintf "%s.%s %s %s" library function_name (parenthesized (List.nth texts 0)) (parenthesized (List.nth texts 1))
      in
      Some (note ^ with_lets lets (if operator = Not_equal then Provenance.stdlib "not" ^ " (" ^ call ^ ")" else parenthesized call)))
  | Not inner ->
    let* inner = read inner in
    Some (parenthesized (Provenance.stdlib "not" ^ " " ^ parenthesized inner))
  | Parenthesized inner -> read inner
  | Negate inner -> (
    (* Unary `-` by the operand's type, through the library's checked negate. *)
    let operand_type = value_type environment inner in
    let text = read inner in
    match operand_type with
    | Some (Named ("I64" | "F64" as library)) ->
      let* text = text in
      Some (parenthesized (library ^ ".negate " ^ parenthesized text))
    | other -> refuse_after_parts (Operator_on_type other))
  | If { condition; then_branch; else_branch } -> (
    let condition = read condition and then_branch = read then_branch in
    let else_branch = Option.map read else_branch in
    let* condition = condition in
    let* then_branch = then_branch in
    match else_branch with
    | None -> Some (Printf.sprintf "(if %s then %s)" condition (parenthesized then_branch))
    | Some else_branch ->
      let* else_branch = else_branch in
      Some (Printf.sprintf "(if %s then %s\nelse %s)" condition (parenthesized then_branch) (parenthesized else_branch)))
  | Match { scrutinee; branches } ->
    let builtin = builtin_called environment scrutinee in
    let error_hint = error_hint environment scrutinee in
    let matched, branch_pattern = match_patterns ?builtin ?error_hint environment branches in
    if takes_out environment scrutinee then
      environment.current_definition.taken_out_binders <-
        List.concat_map (fun (b : branch) -> pattern_binders b.pattern) branches @ environment.current_definition.taken_out_binders;
    let scrutinee = read scrutinee in
    let branch (b : branch) =
      let p = branch_pattern b.pattern and guard = Option.map read b.guard and body = read b.body in
      let* p = p in
      let* guard = branch_guard p guard in
      let p = fst p in
      let* body = body in
      Some (Printf.sprintf "| %s%s -> %s" p guard (parenthesized body))
    in
    let branches = all (List.map branch branches) in
    let* scrutinee = scrutinee in
    let* branches = branches in
    Some (Printf.sprintf "(match %s with\n%s)" (matched scrutinee) (String.concat "\n" branches))
  | Lambda { parameters; body } when captured_vars body = [] && needs_return body -> (
    (* A `return` or `?` in a lambda leaves the lambda: its own Early_return,
       of the lambda's result type, around its body; every `return` and `?`
       inside raises it, as a function's do in its exception form. The
       enclosing function's handler and raising form are put back after. *)
    let result =
      match checked_type environment e with
      | Some (Function { result; _ }) -> Option.bind (written_of_checked environment result) (fun t -> type_text environment t)
      | _ -> None
    in
    let state = environment.current_definition in
    let outer_return = state.has_return and outer_raising = state.in_raising_form in
    state.has_return <- true;
    state.in_raising_form <- false;
    let parameters = all (List.map (pattern environment) parameters) in
    let body = read body in
    state.has_return <- outer_return;
    state.in_raising_form <- outer_raising;
    match result with
    | None -> Refusal.refuse environment.refusals Lambda_result_untyped e; None
    | Some result ->
      let* parameters = parameters in
      let* body = body in
      let value = Provenance.generated "value" in
      Some
        (Printf.sprintf "(fun %s ->\nlet exception Early_return of %s in\ntry\n%s\nwith Early_return %s -> %s)" (String.concat " " parameters) result body
           value.binder value.read))
  | Lambda { parameters; body } ->
    if captured_vars body <> [] then refuse Var_capture
    else
      let parameters = all (List.map (pattern environment) parameters) in
      let body = read body in
      let* parameters = parameters in
      let* body = body in
      Some (Printf.sprintf "(fun %s ->\n%s)" (String.concat " " parameters) body)
  | Block [] -> refuse Empty_block
  | Block statements -> block environment statements
  | Record { base = None; fields = [] } -> Some "()"
  | Record { base = None; fields } when pair_order environment (List.map (fun f -> f.label) fields) <> None ->
    (* A shape port/pairs.txt lists is a pair, its fields in the table's order. *)
    let order = Option.get (pair_order environment (List.map (fun f -> f.label) fields)) in
    let values = List.map (fun f -> f.value) fields in
    let* texts = all (List.map read values) in
    let lets, texts = in_source_order environment values texts in
    let by_label = List.combine (List.map (fun f -> f.label) fields) texts in
    Some (with_lets lets (parenthesized (String.concat ", " (List.map (fun label -> List.assoc label by_label) order))))
  | Record { base; fields } -> (
    match checked_type environment e with
    | None -> refuse (if base = None then Record_literal else Record_update)
    | Some checked -> (
      match record_alias environment checked with
      | None -> refuse (Anonymous_record checked)
      | Some { ocaml_type; roc_name; _ } -> (
        let shapes = environment.cut_over_shapes in
        let groups = Cut_over_shapes.groups_of shapes ~holder:roc_name in
        let group_of f = List.find_opt (fun (g : Cut_over_shapes.group) -> List.mem f.label g.grouped_fields) groups in
        (* A position built from one value's line and column is that value's position. *)
        let position = if base = None && Cut_over_shapes.is_group_type shapes roc_name then position_text environment ~position_type:roc_name fields else None in
        match (position, base) with
        | Some text, _ -> Some text
        | None, Some _ when List.exists (fun f -> group_of f <> None) fields -> refuse (Grouped_field roc_name)
        | _ ->
        let operands = Option.to_list base @ List.map (fun f -> f.value) fields in
        (* A string builder's field (string_builders.ml): an append or a seed. *)
        let is_builder (f : field_value) =
          String_builders.role environment.builders ~roc_type:roc_name ~field:f.label = String_builders.Builder
        in
        let builder_text (v : expression) =
          match String_builders.append_of environment.builders ~module_name:environment.module_name v with
          | Some (b, s) ->
            let b = read b and s = read s in
            let* b = b in
            let* s = s in
            Some (Printf.sprintf "(Rbuilder.append %s %s)" (parenthesized b) (parenthesized s))
          | None ->
            let* v = read v in
            Some (parenthesized ("Rbuilder.of_string " ^ parenthesized v))
        in
        let read_field (f : field_value) = if is_builder f then builder_text f.value else read f.value in
        let base_read = Option.map read base in
        let fields_read = List.map read_field fields in
        let* texts = all (Option.to_list base_read @ fields_read) in
        let lets, texts = in_source_order environment operands texts in
        let base_text, value_texts = if base = None then (None, texts) else (Some (List.hd texts), List.tl texts) in
        (* A cut-over record's grouped fields are one field, written where the
           first of them is (port/cut_over_shapes.txt). *)
        let valued = List.combine fields value_texts in
        let field_text (f, v) =
          match group_of f with
          | None ->
            let v =
              match declared_field_type environment f.label checked with
              | Some expected when not (is_builder f) -> repacked environment ~value:f.value ~expected v
              | _ -> v
            in
            Some (field_name environment ~roc_type:roc_name f.label ^ " = " ^ v)
          | Some g ->
            let held = List.filter (fun ((h : field_value), _) -> List.mem h.label g.grouped_fields) valued in
            if f.label <> (fst (List.hd held)).label then None
            else
              let position =
                match position_text environment ~position_type:g.field_type (List.map fst held) with
                | Some text -> text
                | None ->
                  let position_type = match record_alias environment (Named g.field_type) with Some r -> r.ocaml_type | None -> g.field_type in
                  Printf.sprintf "({ %s } : %s)"
                    (String.concat "; " (List.map (fun ((h : field_value), v) -> field_name environment ~roc_type:g.field_type h.label ^ " = " ^ v) held))
                    position_type
              in
              Some (g.field ^ " = " ^ position)
        in
        let fields = List.filter_map field_text valued in
        let with_base = match base_text with None -> "" | Some b -> parenthesized b ^ " with " in
        Some (with_lets lets (Printf.sprintf "({ %s%s } : %s)" with_base (String.concat "; " fields) ocaml_type)))))
  | Tuple items ->
    let* texts = all (List.map read items) in
    let lets, texts = in_source_order environment items texts in
    Some (with_lets lets (parenthesized (String.concat ", " texts)))
  | List_literal [] -> Some "Rlist.empty"
  | List_literal items ->
    let note = unit_as_data environment e items in
    let* texts = all (List.map read items) in
    let lets, texts = in_source_order environment items texts in
    Some (note ^ with_lets lets ("(Rlist.of_list [ " ^ String.concat "; " texts ^ " ])"))
  | Return_expression returned when environment.current_definition.in_raising_form -> (
    match fault_return environment returned with
    | `Text text -> Some (parenthesized text)
    | `Refused -> None
    | `Needs_handler -> refuse Return_without_handler)
  | Return_expression returned ->
    if not environment.current_definition.has_return then refuse Return_without_handler
    else
      let* returned = read returned in
      Some (parenthesized (Printf.sprintf "%s (Early_return %s)" (Provenance.stdlib "raise") (parenthesized returned)))
  | Try_or_return ({ shape = Call { callee = { shape = Variable n; _ }; _ }; _ } as inner)
    when environment.current_definition.in_raising_form && Faults.names_raising_function environment.faults ~module_name:environment.module_name n ->
    (* The raising form (faults.ml): a raising function's `?` is its call. *)
    read inner
  | Try_or_return inner when environment.current_definition.in_raising_form ->
    let* inner = read inner in
    Some (fault_or_value environment inner)
  | Try_or_return _ when List.mem_assoc e.id environment.current_definition.try_names -> Some (List.assoc e.id environment.current_definition.try_names)
  | Try_or_return inner ->
    if not environment.current_definition.has_return then refuse Return_without_handler
    else
      let* inner = read inner in
      let value = Provenance.generated "value" and error = Provenance.generated "error" in
      Some
        (Printf.sprintf "(match %s with Ok %s -> %s | Error %s -> %s (Early_return (Error %s)))" inner value.binder value.read error.binder
           (Provenance.stdlib "raise") error.read)
  | Crash message ->
    let* message = read message in
    Some (parenthesized ("Crash.crash " ^ message))
  | Unread _ -> None

(* A position (a group's field type, port/cut_over_shapes.txt) whose fields
   are each the same field of one variable: that variable, when it is a
   position, or the field its cut-over record holds them in. None for any
   other record. *)
and position_text environment ~position_type (fields : field_value list) =
  let source (f : field_value) =
    match f.value.shape with
    | Field_access { record = { shape = Variable { qualifier = None; base }; _ } as record; field } when field = f.label -> Some (base, record)
    | _ -> None
  in
  let labels = List.map (fun (f : field_value) -> f.label) fields in
  match List.map source fields with
  | Some (base, record) :: rest when List.for_all (function Some (b, _) -> b = base | None -> false) rest -> (
    match Option.bind (value_type environment record) (record_alias environment) with
    | Some r when r.roc_name = position_type -> expression environment record
    | Some r -> (
      match Cut_over_shapes.group_of_fields environment.cut_over_shapes ~holder:r.roc_name labels with
      | Some g when g.field_type = position_type ->
        let* text = expression environment record in
        Some (Printf.sprintf "(%s : %s).%s" text r.ocaml_type g.field)
      | _ -> None)
    | None -> None)
  | _ -> None

(* A call's argument at [index]. A record literal passed to an annotated
   function of the run takes that function's parameter type's names among
   the ones that settle a shape several declared records share
   (record_alias's `annotation_types`), as the caller's own annotation
   does: `with_signature(reader, { site, parameters, result })` is a
   KavaReaderAnnotations.WrittenSignature, not the KavaState.TypedFunction
   of the same field names. The one place a callee's annotation reaches a
   caller. Its limit: the names are taken as the annotation writes them,
   and the shapes they settle are qualified (`Q.Place`), so an annotation
   writing an unqualified name settles nothing (kava qualifies every type
   it names; the reader qualifies a file-level one). *)
and argument environment (callee : name) index (a : expression) =
  let parameter_type =
    match (a.shape, callee.qualifier) with
    | Record { base = None; _ }, Some q -> (
      match List.assoc_opt (q, callee.base) environment.parameter_annotations with
      | Some parameters -> List.nth_opt parameters index
      | None -> None)
    | _ -> None
  in
  match parameter_type with
  | None -> expression environment a
  | Some parameter_type ->
    let state = environment.current_definition in
    let saved = state.annotation_types in
    state.annotation_types <- annotation_type_names parameter_type @ saved;
    let text = expression environment a in
    state.annotation_types <- saved;
    text

(* A block: its statements in order, its value the last one's, or `()`
   (Roc's `{}`) when the last is no expression. *)
and block environment statements =
  let rec chain = function
    | [] -> Some "()"
    | [ { shape = Expression_statement last; _ } ] -> expression environment last
    | [ ({ shape = Return returned; _ } as last) ] -> return_text environment last returned
    | (first : statement) :: rest -> (
      let first_text = statement environment first in
      let rest_text = chain rest in
      let* first_text = first_text in
      let* rest_text = rest_text in
      Some (first_text ^ "\n" ^ rest_text))
  in
  (* Shadowing and the fold hold per block: this block's `var`s, for its own statements. *)
  let saved = environment.current_definition.var_modes in
  environment.current_definition.var_modes <- var_modes statements @ saved;
  let body = chain statements in
  environment.current_definition.var_modes <- saved;
  let* body = body in
  Some ("begin\n" ^ body ^ "\nend")

(* `let* tried_n = <the ?'s operand> in` for each `?` [within] evaluates
   directly, in order; each `?` then reads its name. Which `?`s, and whether
   hoisting them keeps Roc's order, is totality.ml's
   (Totality.hoistable_tries); where it doesn't, it is refused, as
   Hoist_breaks_order, and the definition takes the exception form, which
   evaluates each `?` in place. The raising form (faults.ml) hoists
   nothing: its `?`s are evaluated in place. *)
and hoist environment ~within =
  if environment.current_definition.in_raising_form then Some ""
  else
  match Totality.hoistable_tries environment.totality ~typed:(totality_typed environment) ~within with
  | Error first -> refuse environment first Hoist_breaks_order
  | Ok tries ->
  let bind (t : expression) =
    match t.shape with
    | Try_or_return inner ->
      (* `(match ... { ... f()? ... })?`: the operand is itself in a result
         position (its own `?`s let*s, its Err the operand's value). *)
      let* text = if needs_return inner then tail environment inner else expression environment inner in
      let name = Provenance.generated (generated_name environment (Printf.sprintf "tried_%d" (List.length environment.current_definition.try_names + 1))) in
      environment.current_definition.try_names <- (t.id, name.read) :: environment.current_definition.try_names;
      environment.uses_let_star <- true;
      Some (Printf.sprintf "let* %s = %s in\n" name.binder text)
    | _ -> Some ""
  in
  let* lets = all (List.map bind tries) in
  Some (String.concat "" lets)

(* An expression in the function's result position: `?` becomes `let*`
   and `return` its value, with no exception, so a tail call stays one.
   Which parts are in the position is Faults.result_step's, the rule's one
   home; this writes them. *)
and tail ?(wrap = false) environment (e : expression) : string option =
  let tail = tail ~wrap in
  match Faults.result_step e with
  | Statements statements -> tail_block ~wrap environment statements
  | Parenthesized_value inner -> tail environment inner
  | Returned_value _ when wrap -> refuse environment e Return_without_handler
  | Returned_value returned -> tail environment returned
  | Both_branches { condition; then_branch; else_branch } ->
    let* lets = hoist environment ~within:[ condition ] in
    let condition = expression environment condition in
    let then_text = tail environment then_branch and else_text = tail environment else_branch in
    let* condition = condition in
    let* then_text = then_text in
    let* else_text = else_text in
    Some (lets ^ Printf.sprintf "(if %s then %s\nelse %s)" condition (parenthesized then_text) (parenthesized else_text))
  | Every_branch { scrutinee; branches } ->
    let builtin = builtin_called environment scrutinee in
    let error_hint = error_hint environment scrutinee in
    let matched, branch_pattern = match_patterns ?builtin ?error_hint environment branches in
    let* lets = hoist environment ~within:[ scrutinee ] in
    let scrutinee = expression environment scrutinee in
    let branch (b : branch) =
      let p = branch_pattern b.pattern and guard = Option.map (expression environment) b.guard and body = tail environment b.body in
      let* p = p in
      let* guard = branch_guard p guard in
      let p = fst p in
      let* body = body in
      Some (Printf.sprintf "| %s%s -> %s" p guard (parenthesized body))
    in
    let branches = all (List.map branch branches) in
    let* scrutinee = scrutinee in
    let* branches = branches in
    Some (lets ^ Printf.sprintf "(match %s with\n%s)" (matched scrutinee) (String.concat "\n" branches))
  | Given when environment.current_definition.in_raising_form -> result_position_value environment e
  | Given ->
    let* lets = hoist environment ~within:[ e ] in
    let* text = expression environment e in
    (* A builtin's result given as the function's own, its error one bare
       tag (`tracked_of = |path, variable| path.find_first(...)`, a
       Try(Tracked, [NotFound])): the library's error is its own variant
       (Rlist.find_first_error, docs/builtins.md), so it becomes the
       function's tag. *)
    let* text =
      match (builtin_called environment e, Options.lone_error_tag (checked_type environment e)) with
      | Some builtin, Some tag when Names.builtin_error environment.names ~builtin tag <> None && not wrap ->
        let* written = constructor environment e tag in
        Some (Printf.sprintf "(Result.map_error (fun _ -> %s) %s)" written (parenthesized text))
      | _ -> Some text
    in
    (* Lifted (a value whose `?`s are inside its branches): each value is an Ok. *)
    Some (lets ^ if wrap then "Ok " ^ parenthesized text else text)

and tail_block ?(wrap = false) environment statements =
  let tail = tail ~wrap in
  let saved = environment.current_definition.var_modes in
  environment.current_definition.var_modes <- result_block_modes saved statements;
  let rec go statements =
    match Faults.block_step ~carries:(loop_carries environment.current_definition.var_modes) statements with
    | No_statements -> Some (if wrap then "Ok ()" else "()")
    | Last_value last -> tail environment last
    | Return_statement (s, _) when wrap -> refuse environment s Return_without_handler
    | Carried_loop { loop = s; condition; loop_body; loop_statements; rest } ->
      (* The loop as a tail-recursive local function (loops.ml). *)
      let carried = Loops.carried ~threaded:(fun v -> List.assoc_opt v environment.current_definition.var_modes = Some Fold) s in
      environment.current_definition.loop_count <- environment.current_definition.loop_count + 1;
      let name = generated_name environment (Printf.sprintf "loop_%d" environment.current_definition.loop_count) in
      let loop_function = Provenance.generated name in
      let parameters = List.map (fun v -> Provenance.emit ~provenance:(loop_var_binder environment s ~body:loop_body v) (var_name environment v)) carried in
      let arguments = List.map (fun v -> Provenance.emit ~provenance:(loop_var_read_before environment s v) (var_name environment v)) carried in
      let* lets = hoist environment ~within:[ condition ] in
      let condition = expression environment condition in
      (* The call that goes round again: the emitter's own nodes, each
         registered by its synthetic id (the loop function's read; each
         carried var's value at the body's end). *)
      let callee_id = synthetic_node_id () in
      let argument_ids = List.map (fun v -> (v, synthetic_node_id ())) carried in
      let again =
        { loop_body with
          span = None;
          shape =
            Call
              { callee = { loop_body with id = callee_id; span = None; shape = Variable { qualifier = None; base = name } };
                arguments = List.map (fun (v, id) -> { loop_body with id; span = None; shape = Variable { qualifier = None; base = v } }) argument_ids } }
      in
      let state = environment.current_definition in
      let saved_synthetic = state.synthetic_reads and saved_generated = state.generated_reads in
      state.synthetic_reads <- List.map (fun (v, id) -> (id, loop_var_read_at_body_end environment s v)) argument_ids @ saved_synthetic;
      state.generated_reads <- (callee_id, loop_function.read) :: saved_generated;
      let body = tail_block ~wrap environment (Faults.loop_round s loop_statements again) in
      state.synthetic_reads <- saved_synthetic;
      state.generated_reads <- saved_generated;
      let continuation = go rest in
      let* condition = condition in
      let* body = body in
      let* continuation = continuation in
      Some (Loops.text ~name:loop_function ~parameters ~arguments ~lets ~condition ~body ~continuation)
    | Return_statement (_, returned) -> tail environment returned
    | Next_statement (({ shape = Let { pattern = { shape = Binding name; _ } as bound_to; bound }; _ } : statement), rest)
      when Totality.direct_tries bound = [] && needs_return bound && not environment.current_definition.in_raising_form ->
      (* A value whose `?`s sit inside its branches or blocks: lifted to a
         Try (each of its values an Ok), bound with let*, so a `?` inside
         ends the function as Roc's does. *)
      let lifted = tail_lifted environment bound in
      let rest_text = go rest in
      let* ocaml, note = bound_name environment bound_to name in
      let* lifted = lifted in
      let* rest_text = rest_text in
      environment.uses_let_star <- true;
      Some (Printf.sprintf "%slet* %s = %s in\n%s" note ocaml (parenthesized lifted) rest_text)
    | Next_statement (({ shape = Expression_statement { shape = If { condition; then_branch; else_branch = None }; _ }; _ } : statement), rest)
      when needs_return then_branch && not environment.current_definition.in_raising_form ->
      (* `if c { f()? }`, a statement whose `?`s sit in its branch: lifted to
         a Try of `{}` as a let's value is (its branch's value an Ok, the
         missing else `Ok ()`), bound with let*, so a failing `?` ends the
         function as Roc's does. *)
      let* lets = hoist environment ~within:[ condition ] in
      let condition = expression environment condition in
      let then_text = tail_lifted environment then_branch in
      let rest_text = go rest in
      let* condition = condition in
      let* then_text = then_text in
      let* rest_text = rest_text in
      environment.uses_let_star <- true;
      Some (lets ^ Printf.sprintf "let* () = (if %s then %s\nelse Ok ()) in\n%s" condition (parenthesized then_text) rest_text)
    | Returning_if { condition; then_branch; rest } ->
      (* `if c { ... return x }` then the rest: the rest is the else. *)
      let* lets = hoist environment ~within:[ condition ] in
      let condition = expression environment condition in
      let then_text = tail environment then_branch and rest_text = go rest in
      let* condition = condition in
      let* then_text = then_text in
      let* rest_text = rest_text in
      Some (lets ^ Printf.sprintf "(if %s then %s\nelse %s)" condition (parenthesized then_text) (parenthesized rest_text))
    | Continuing_match { scrutinee; branches; rest } ->
      (* A match whose branches return but one: that one goes on with the rest. *)
      let builtin = builtin_called environment scrutinee in
      let error_hint = error_hint environment scrutinee in
      let matched, branch_pattern = match_patterns ?builtin ?error_hint environment branches in
      let* lets = hoist environment ~within:[ scrutinee ] in
      let scrutinee = expression environment scrutinee in
      let branch (b : branch) =
        let p = branch_pattern b.pattern and guard = Option.map (expression environment) b.guard in
        let body =
          if Faults.always_returns b.body then tail environment b.body
          else
            let first = expression environment b.body and rest_text = go rest in
            let* first = first in
            let* rest_text = rest_text in
            Some (first ^ ";\n" ^ rest_text)
        in
        let* p = p in
        let* guard = branch_guard p guard in
      let p = fst p in
        let* body = body in
        Some (Printf.sprintf "| %s%s -> %s" p guard (parenthesized body))
      in
      let branches = all (List.map branch branches) in
      let* scrutinee = scrutinee in
      let* branches = branches in
      Some (lets ^ Printf.sprintf "(match %s with\n%s)" (matched scrutinee) (String.concat "\n" branches))
    | Next_statement (s, rest) ->
      let* lets = hoist environment ~within:(Totality.statement_hoist_scope s) in
      let text = statement environment s in
      let rest_text = go rest in
      let* text = text in
      let* rest_text = rest_text in
      Some (lets ^ text ^ "\n" ^ rest_text)
  in
  let body = go statements in
  environment.current_definition.var_modes <- saved;
  let* body = body in
  Some ("begin\n" ^ body ^ "\nend")

and tail_lifted environment e = tail ~wrap:true environment e

(* The raising form's value of [e], a Try in a result position, as
   Faults.result_value decides it. *)
and result_position_value environment (e : expression) =
  match
    Faults.result_value e
      ~raising_call:(Faults.names_raising_function environment.faults ~module_name:environment.module_name)
      ~next_round:(fun id -> List.mem_assoc id environment.current_definition.generated_reads)
  with
  | Ok_value value -> expression environment value
  | Raised error ->
    let* error = expression environment error in
    Some (fault_raise_text error)
  | Itself e -> expression environment e
  | Or_fault e ->
    let* text = expression environment e in
    Some (fault_or_value environment text)

(* A `return` of [returned] in the raising form, outside a result position:
   an Err raises Fault with no handler; anything else leaves through the
   function's Early_return, of the Ok type, which needs [has_return]. *)
and fault_return environment (returned : expression) =
  if Faults.is_err_tag returned then match result_position_value environment returned with Some text -> `Text text | None -> `Refused
  else if not environment.current_definition.has_return then `Needs_handler
  else
    match result_position_value environment returned with
    | Some text -> `Text (Printf.sprintf "%s (Early_return %s)" (Provenance.stdlib "raise") (parenthesized text))
    | None -> `Refused

and return_text environment (s : statement) returned =
  if environment.current_definition.in_raising_form then
    match fault_return environment returned with
    | `Text text -> Some text
    | `Refused -> None
    | `Needs_handler -> refuse environment s Return_without_handler
  else
  if not environment.current_definition.has_return then refuse environment s Return_without_handler
  else
    let* returned = expression environment returned in
    Some (Printf.sprintf "%s (Early_return %s)" (Provenance.stdlib "raise") (parenthesized returned))

and statement environment (s : statement) : string option =
  let refuse kind =
    List.iter (fun part -> ignore (expression environment part)) (statement_parts s);
    refuse environment s kind
  in
  note_taken_out environment s;
  match s.shape with
  | Let { pattern = { shape = Binding name; _ } as bound_to; bound = bound_expression } ->
    let bound = expression environment bound_expression in
    let* ocaml, note = bound_name environment bound_to name in
    let* bound = bound in
    (* A lambda whose body reads its own binding (Roc's scoping puts it
       there, `name_resolution`) is a local recursive function. *)
    let recursive =
      match bound_expression.shape with
      | Lambda _ ->
        let inside = node_ids bound_expression in
        List.exists
          (fun ((id, spelling), binder) -> spelling = name && binder = Some bound_to.id && List.mem id inside)
          environment.current_definition.roc_reads
      | _ -> false
    in
    Some (Printf.sprintf "%slet %s%s = %s in" note (if recursive then "rec " else "") ocaml bound)
  | Let { pattern = bound_to; bound } ->
    let value_alias = match checked_type environment bound with Some (Named _ as named) -> record_alias environment named | _ -> None in
    let bound_to = pattern ?value_alias environment bound_to and bound = expression environment bound in
    let* bound_to = bound_to in
    let* bound = bound in
    Some (Printf.sprintf "let %s = %s in" bound_to bound)
  | Var { variable; initial } ->
    let initial = expression environment initial in
    let* _ = bound_name environment s (String.sub variable 1 (String.length variable - 1)) in
    let* initial = initial in
    let reference =
      match List.assoc_opt variable environment.current_definition.var_modes with Some (Shadowing | Fold) -> "" | _ -> "ref "
    in
    let reference = if reference = "" then "" else Provenance.stdlib "ref" ^ " " in
    (* A ref holds every version of the var; otherwise this binder holds its first. *)
    let version = if reference = "" then Some s.id else None in
    Some (Printf.sprintf "let %s = %s%s in" (Provenance.emit ~provenance:(Roc_var_binder { var = s.id; version }) (var_name environment variable)) reference (parenthesized initial))
  | Assign { variable; assigned } ->
    let* assigned = expression environment assigned in
    if List.mem (List.assoc_opt variable environment.current_definition.var_modes) [ Some Shadowing; Some Fold ] then
      Some (Printf.sprintf "let %s = %s in" (Provenance.emit ~provenance:(assigned_binder environment s variable) (var_name environment variable)) assigned)
    else Some (Printf.sprintf "%s := %s;" (Provenance.emit ~provenance:(assigned_read environment s variable) (var_name environment variable)) assigned)
  | For { item; items; body = { shape = Block loop_statements; _ } as loop_body }
    when List.exists
           (fun (v, mode) -> mode = Fold && List.mem v (List.concat_map statement_assignments loop_statements))
           environment.current_definition.var_modes ->
    (* The fold: the loop's assignments to the var shadow it, and the body
       ends with its value, the accumulator for the next item. *)
    let variable =
      fst
        (List.find
           (fun (v, mode) -> mode = Fold && List.mem v (List.concat_map statement_assignments loop_statements))
           environment.current_definition.var_modes)
    in
    let expected =
      match value_type environment items with
      | Some (Applied { constructor = "List"; arguments = [ item_type ] }) ->
        Option.map (fun r -> r.ocaml_type) (record_alias environment item_type)
      | _ -> None
    in
    let item = pattern ?expected environment item and items = expression environment items in
    environment.loop_depth <- environment.loop_depth + 1;
    let state = environment.current_definition in
    let saved_synthetic = state.synthetic_reads in
    (* The body's closing read of the accumulator: the emitter's own node. *)
    let accumulator_id = synthetic_node_id () in
    state.synthetic_reads <- (accumulator_id, loop_var_read_at_body_end environment s variable) :: saved_synthetic;
    let accumulated =
      expression environment
        { loop_body with
          shape =
            Block
              (loop_statements
              @ [ { loop_body with span = None; shape = Expression_statement { loop_body with id = accumulator_id; span = None; shape = Variable { qualifier = None; base = variable } } } ]) }
    in
    state.synthetic_reads <- saved_synthetic;
    environment.loop_depth <- environment.loop_depth - 1;
    let* item = item in
    let* items = items in
    let* accumulated = accumulated in
    let x = var_name environment variable in
    (* After the fold, the var's version is the `for`'s; inside, each item
       starts at the body's entry; the first round reads the version before. *)
    let result = Provenance.emit ~provenance:(loop_var environment s variable (fun v -> Roc_var_binder { var = v.var_binding; version = Some s.id })) x in
    let accumulator = Provenance.emit ~provenance:(loop_var_binder environment s ~body:loop_body variable) x in
    let initial = Provenance.emit ~provenance:(loop_var_read_before environment s variable) x in
    Some (Printf.sprintf "let %s = Rlist.fold_left (fun %s %s ->\n%s) %s %s in" result accumulator item accumulated initial (parenthesized items))
  | Return returned ->
    let* text = return_text environment s returned in
    Some (text ^ ";")
  | While { condition; body } ->
    let condition = expression environment condition in
    environment.loop_depth <- environment.loop_depth + 1;
    let body = expression environment body in
    environment.loop_depth <- environment.loop_depth - 1;
    let* condition = condition in
    let* body = body in
    Some (Printf.sprintf "while %s do\n%s\ndone;" condition body)
  | For { item; items; body } ->
    let expected =
      match value_type environment items with
      | Some (Applied { constructor = "List"; arguments = [ item_type ] }) ->
        Option.map (fun r -> r.ocaml_type) (record_alias environment item_type)
      | _ -> None
    in
    let item = pattern ?expected environment item and items = expression environment items in
    environment.loop_depth <- environment.loop_depth + 1;
    let body = expression environment body in
    environment.loop_depth <- environment.loop_depth - 1;
    let* item = item in
    let* items = items in
    let* body = body in
    Some (Printf.sprintf "Rlist.iter %s (fun %s ->\n%s);" (parenthesized items) item body)
  | Annotation _ -> refuse Local_annotation
  | Expression_statement e ->
    let* text = expression environment e in
    Some (text ^ ";")
  | Unread_statement _ -> None

(* The module's Fault exception and its `or_fault`, when its functions
   raise (faults.ml): declared after its types, before its functions. *)
let fault_preamble environment =
  match Faults.fault_type environment.faults environment.module_name with
  | None -> ""
  | Some t -> (
    match type_text environment t with
    | Some text ->
      let value = Provenance.generated "value" and error = Provenance.generated "error" in
      Printf.sprintf "exception Fault of %s\n\n(* A result's value, or its Err raised as Fault. *)\nlet %s = function Ok %s -> %s | Error %s -> %s (Fault %s)\n\n" text
        (Provenance.emit ~provenance:(Module_value (environment.module_name ^ ".or_fault")) "or_fault")
        value.binder value.read error.binder (Provenance.stdlib "raise") error.read
    | None -> "")

(* A type declaration's `name = body`, for one `type ... and ...` group. *)
let type_declaration environment (d : type_declaration) =
  (* The cut-over module's record of the same fields, if any (its twin). *)
  let twin =
    match d.definition.shape with
    | Type_record fields ->
      let names = List.sort compare (List.map (fun f -> f.field_name) fields) in
      List.find_map
        (fun (q, alias_fields) ->
          if alias_fields = names && List.mem (String.sub q 0 (String.index q '.')) environment.cut_over then Some q else None)
        environment.imported_aliases
    | _ -> None
  in
  let* body =
    match d.definition.shape with
    | Type_record [] -> Some "unit"
    | Type_record _ when twin <> None ->
      (* Roc's aliases are structural, so a record with a cut-over type's
         fields is that type: port/cut_over_shapes.txt says so, and the
         declaration is gone before translation. One left is refused, never
         declared twice. *)
      refuse_here environment d.definition (Twin_of_cut_over (Option.get twin))
    | Type_record fields ->
      (* A declared record's fields, through names.txt's `Module.Type:field` lines. *)
      let roc_type = environment.module_name ^ "." ^ d.type_name in
      let* fields =
        all
          (List.map
             (fun f ->
               let name = field_name environment ~roc_type f.field_name in
               (* A string builder's field (string_builders.ml), or the reason it is not one. *)
               let builder, note =
                 match String_builders.role environment.builders ~roc_type ~field:f.field_name with
                 | String_builders.Builder -> (true, "")
                 | String_builders.Declined why -> (false, marker environment "string-builder-declined" f.field_type why)
                 | String_builders.Plain -> (false, "")
               in
               let field_type = if builder then Some "Rbuilder.t" else type_text environment f.field_type in
               Option.map (fun ty -> preposition_note environment f.field_type name ^ note ^ name ^ " : " ^ ty) field_type)
             fields)
      in
      Some ("{ " ^ String.concat "; " fields ^ " }")
    | Type_tag_union tags -> (
      match Options.find environment.options (environment.module_name ^ "." ^ d.type_name) with
      | Some o ->
        (* An option (options.ml): its payload's type. *)
        let* payload = type_text environment o.payload_type in
        Some (payload ^ " option")
      | None ->
      (* A declared union's tags, through names.txt's `Module.Type:Tag` lines. *)
      let roc_type = environment.module_name ^ "." ^ d.type_name in
      let tag (t : tag_type) =
        let name = constructor ~roc_type environment d.definition t.tag_name in
        let payloads = all (List.map (type_text environment) t.payload_types) in
        let* name = name in
        let* payloads = payloads in
        Some (if payloads = [] then name else name ^ " of " ^ String.concat " * " payloads)
      in
      let* tags = all (List.map tag tags) in
      Some (String.concat " | " tags))
    | _ -> type_text environment d.definition
  in
  let body =
    match d.named_for with
    | None -> body
    | Some place ->
      let kind = match d.definition.shape with Type_tag_union _ -> "anonymous-union-type" | _ -> "anonymous-record-type" in
      marker environment kind d.definition ("named for " ^ place) ^ body
  in
  let name = Names.type_name environment.names d.type_name in
  let body = preposition_note environment d.definition name ^ body in
  match List.map (fun p -> "'" ^ p) d.type_parameters with
  | [] -> Some (Printf.sprintf "%s = %s" name body)
  | [ one ] -> Some (Printf.sprintf "%s %s = %s" one name body)
  | many -> Some (Printf.sprintf "(%s) %s = %s" (String.concat ", " many) name body)

(* The triage markers for a function's destructured record parameters
   (docs/PLAN.md): `record-as-named-arguments`, the finished analysis of
   whether the record is named arguments in disguise, and `unread-field`,
   the fields it never binds. *)

(* The fields a parameter's annotated type declares: its own module's alias
   (generic or not) or another module's. *)
let annotation_fields environment (t : type_expression) =
  let named = match t.shape with Type_name n -> Some n | Type_apply { constructor; _ } -> Some constructor | _ -> None in
  Option.bind named (fun n ->
      match String.rindex_opt n '.' with
      | Some at when String.sub n 0 at = environment.module_name ->
        List.assoc_opt (String.sub n (at + 1) (String.length n - at - 1)) environment.record_aliases
      | Some _ -> List.assoc_opt n environment.imported_aliases
      | None -> None)

let record_parameter_notes environment (d : definition) ~function_name ~index (p : pattern) (parameter_type : type_expression)
    ~parameter_names =
  match p.shape with
  | Record_pattern fields -> (
    let bound = List.map fst fields in
    let unread =
      match annotation_fields environment parameter_type with
      | Some declared -> List.filter (fun f -> not (List.mem f bound)) declared
      | None -> []
    in
    let unread_note =
      if unread = [] then ""
      else marker environment "unread-field" p (Printf.sprintf "%s never reads %s" function_name (String.concat ", " unread))
    in
    (* The labels a labelled signature would take: each bound field, and a
       nested record pattern's own fields in its place. *)
    let labels =
      List.concat_map
        (fun (label, (inner : pattern)) ->
          match inner.shape with Record_pattern nested -> List.map fst nested | _ -> [ label ])
        fields
    in
    let calls = Option.value (List.assoc_opt d.definition_name environment.calls_to) ~default:[] in
    let arguments = List.filter_map (fun args -> List.nth_opt args index) calls in
    let literal_fields (a : expression) = match a.shape with Record { base = None; fields } -> Some fields | _ -> None in
    let literals = List.filter_map literal_fields arguments in
    let all_literal = arguments <> [] && List.length literals = List.length arguments in
    (* A string field every caller fills with a literal, from a few values: a tag candidate. *)
    let tag_candidates =
      if not all_literal then []
      else
        List.filter_map
          (fun label ->
            let values =
              List.map
                (fun fields ->
                  match List.find_opt (fun f -> f.label = label) fields with
                  | Some { value = { shape = String_literal [ Text s ]; _ }; _ } -> Some s
                  | _ -> None)
                literals
            in
            if List.mem None values then None
            else
              let distinct = List.sort_uniq compare (List.filter_map Fun.id values) in
              if List.length distinct <= 8 then
                Some (Printf.sprintf "%s only %s" label (String.concat ", " (List.map (Printf.sprintf "%S") distinct)))
              else None)
          bound
    in
    let signature =
      String.concat " "
        (function_name
        :: List.mapi (fun i name -> if i = index then String.concat " " (List.map (fun l -> "~" ^ l) labels) else name) parameter_names)
    in
    let analysis =
      Printf.sprintf "%d callers%s; reads %s%s; suggested: %s" (List.length calls)
        (if all_literal then ", every one a literal" else if calls = [] then "" else ", not all literals")
        (if unread = [] then "every field" else "all but " ^ String.concat ", " unread)
        (if tag_candidates = [] then ""
         else
           "; tag candidates: " ^ String.concat "; " tag_candidates
           ^ if environment.is_printer then " (printed in the oracle: keep the strings)" else "")
        signature
    in
    (* Named arguments in disguise only where some caller builds the record. *)
    (if literals = [] then "" else marker environment "record-as-named-arguments" p analysis) ^ unread_note)
  | _ -> ""

(* The deepest nesting of blocks inside an expression. *)
let rec nesting (e : expression) =
  let deepest = List.fold_left (fun acc part -> max acc (nesting part)) 0 in
  match e.shape with
  | Block statements -> 1 + deepest (List.concat_map statement_parts statements)
  | _ -> deepest (parts e)

let long_function_lines = 40
let deep_nesting_levels = 5

(* A definition's parameters and body: a value's are none and itself. *)
let parameters_and_body (d : definition) =
  match d.definition_value.shape with Lambda { parameters; body } -> (parameters, body) | _ -> ([], d.definition_value)

(* The `var` renames of a definition, function or value, each var with its
   new name: names.txt keys it by the var's initial type
   (`ParserBasics.State:$onward state`) or by the function
   (`Module.function:$x name`). A var names.txt doesn't name, spelled as
   a parameter or another binding of the definition (`var $reader =
   reader`, KavaReaderGrammar.class_invariants, which reads `reader`
   after it), would shadow that binding under OCaml's one spelling, so it
   is primed (`reader'`), a spelling no Roc name can take. *)
let definition_var_renames environment (d : definition) =
  let parameters, body = parameters_and_body d in
  let plain_binders =
    List.concat_map pattern_binds parameters @ List.filter_map (fun (n, is_var) -> if is_var then None else Some n) (binders body)
  in
  List.filter_map
    (fun (variable, (initial : expression)) ->
      let by_type =
        match value_type environment initial with
        | Some (Named t) -> Some (t ^ ":" ^ variable)
        | Some (Applied { constructor; _ }) -> Some (constructor ^ ":" ^ variable)
        | _ -> None
      in
      let by_function = environment.module_name ^ "." ^ d.definition_name ^ ":" ^ variable in
      let named =
        List.find_map
          (fun key -> if Names.is_renamed environment.names key then Some (variable, fst (Names.value environment.names key)) else None)
          (Option.to_list by_type @ [ by_function ])
      in
      match named with
      | Some _ -> named
      | None ->
        let bare = String.sub variable 1 (String.length variable - 1) in
        if List.mem bare plain_binders then Some (variable, fst (Names.value environment.names bare) ^ "'") else None)
    (var_initials body)

(* One Roc binding as `name_resolution` walks it: its Roc name (a var's
   `$` kept) and the node that binds it. *)
type scoped_binding = { roc_spelling : string; bound_at : unit located }

(* What `name_resolution` gives: the vars it refused (Var_shadows_var),
   each at its `var` statement; every OCaml spelling the definition binds
   or reads (`generated_name` avoids them); and the Roc side the emitter
   labels its names with. *)
type name_resolution = {
  var_shadow_refusals : (unit located * Refusal.kind) list;
  ocaml_spellings : string list;
  roc_reads : ((int * string) * int option) list;  (** see [definition_state.roc_reads] *)
  var_versions : ((int * string) * int) list;  (** see [definition_state.var_versions] *)
  vars_at_loops : (int * (string * loop_var) list) list;  (** see [definition_state.vars_at_loops] *)
  walk_answers : Can_bindings.walk_answer list;  (** each read and assignment with the walk's binding, by spans, for the check against Roc's Can *)
}


(* Roc's scoping of a definition, walked once before any text is emitted
   (docs/PLAN.md, "Checking the emitted OCaml"). The walk keeps Roc's
   scopes: parameters, pattern binders, lets (a declaration's own name in
   its right side, as Roc's Can does), vars (each bound from its
   declaration to its block's end). It gives each read the Roc binding it
   reaches (`roc_reads`), each var read its version in Roc's order
   (`var_versions`), and the vars at each loop (`vars_at_loops`): the
   labels the emitter writes and transpiler/checks/check_names.ml holds OCaml's own
   resolution to. It is the checker's oracle, not a model of OCaml's
   scoping, which the check reads from the build itself. It also collects
   every OCaml spelling the definition binds or reads, which generated
   names avoid, and refuses a `var` declared where a var of its Roc name
   is in scope (Var_shadows_var: the order rules, totality.ml, know a var
   by its name). No refusal stops the walk. [environment.current_definition.var_renames] must be
   set first. *)
let name_resolution environment (d : definition) : name_resolution =
  let parameters, body = parameters_and_body d in
  let var_shadow_refusals = ref [] and spellings = ref [] and roc_reads = ref [] and var_versions = ref [] and vars_at_loops = ref [] and walk_answers = ref [] in
  (* Each var binding's current version, in Roc's order: the node of its
     `var` statement, then of each assignment, a loop body's entry, a
     fold's `for` (see [loop_var]). *)
  let versions : (int, int) Hashtbl.t = Hashtbl.create 16 in
  let at (node : _ located) : unit located = { id = node.id; roc_kind = node.roc_kind; span = node.span; shape = () } in
  let spelled ocaml_name =
    spellings := ocaml_name :: !spellings;
    ocaml_name
  in
  let spelling roc_spelling = spelled (if is_var roc_spelling then var_name environment roc_spelling else fst (Names.value environment.names roc_spelling)) in
  let bind scope (node : _ located) roc_spelling =
    ignore (spelling roc_spelling);
    { roc_spelling; bound_at = at node } :: scope
  in
  (* A pattern binding a var's `$` name is bound_name's refusal (Var_in_pattern). *)
  let bind_pattern scope (p : pattern) =
    List.fold_left (fun scope (n, node) -> if is_var n then scope else bind scope node n) scope (pattern_bindings p)
  in
  let read ?(at_node : _ located option) ?(assignment = false) scope roc_spelling =
    let target = List.find_opt (fun b -> b.roc_spelling = roc_spelling) scope in
    Option.iter
      (fun (node : _ located) ->
        roc_reads := ((node.id, roc_spelling), Option.map (fun b -> b.bound_at.id) target) :: !roc_reads;
        let walk : Can_bindings.walk_binding =
          match target with
          | Some { bound_at = { roc_kind = "s-var"; span; _ }; _ } -> Walk_var { statement = span; name = roc_spelling }
          | Some b -> Walk_pattern b.bound_at.span
          | None -> Walk_module_value roc_spelling
        in
        walk_answers := { Can_bindings.read_span = node.span; read_name = roc_spelling; assignment; walk } :: !walk_answers;
        match target with
        | Some b when is_var roc_spelling && Hashtbl.mem versions b.bound_at.id ->
          var_versions := ((node.id, roc_spelling), Hashtbl.find versions b.bound_at.id) :: !var_versions
        | _ -> ())
      at_node;
    ignore (spelling roc_spelling)
  in
  (* The vars Roc's scoping has at a loop statement, each with its version
     before the loop, for the reads the emitter adds to the loop. *)
  let vars_in_scope scope =
    List.rev
      (List.fold_left
         (fun found b ->
           if is_var b.roc_spelling && not (List.mem_assoc b.roc_spelling found) then (b.roc_spelling, b.bound_at.id) :: found
           else found)
         [] scope)
  in
  (* A loop at [s] whose body [body] assigns [assigned]: each such var's
     version is the body's at its entry (the round's value), and [after]
     once the loop is done. Gives the vars with their versions before the
     loop, for [finish_loop]. *)
  let start_loop scope (body : expression) =
    let assigned = List.sort_uniq compare (assignments body) in
    let vars = List.map (fun (name, binding) -> (name, binding, Hashtbl.find_opt versions binding)) (vars_in_scope scope) in
    List.iter (fun (name, binding, _) -> if List.mem name assigned then Hashtbl.replace versions binding body.id) vars;
    (assigned, vars)
  in
  let finish_loop (s : statement) ~after (assigned, vars) =
    vars_at_loops :=
      ( s.id,
        List.filter_map
          (fun (name, binding, before) ->
            Option.map
              (fun version_before ->
                (name, { var_binding = binding; version_before; version_at_body_end = Option.value ~default:version_before (Hashtbl.find_opt versions binding) }))
              before)
          vars )
      :: !vars_at_loops;
    List.iter (fun (name, binding, _) -> if List.mem name assigned then Hashtbl.replace versions binding after) vars
  in
  let rec walk scope (e : expression) =
    match e.shape with
    | Variable { qualifier = None; base } ->
      read ~at_node:e scope base
    | Variable { qualifier = Some q; base } -> (
      (* The module's own names, which the translation may spell
         unqualified: a generated name avoids their spellings. *)
      let text =
        if q = environment.module_name then Some (function_name environment ~module_name:q base)
        else if String.contains q '.' then nominal_function environment q base
        else None
      in
      match text with
      | Some ocaml_name when not (String.contains ocaml_name '.') -> ignore (spelled ocaml_name)
      | _ -> ())
    | Lambda { parameters; body } -> walk (List.fold_left (fun scope p -> bind_pattern scope p) scope parameters) body
    | Match { scrutinee; branches } ->
      walk scope scrutinee;
      List.iter
        (fun (b : branch) ->
          let inner = bind_pattern scope b.pattern in
          Option.iter (walk inner) b.guard;
          walk inner b.body)
        branches
    | Block statements -> ignore (walk_statements scope statements)
    | _ -> List.iter (walk scope) (parts e)
  (* The statements of a block; the scope after the last. *)
  and walk_statements scope = function
    | [] -> scope
    | (s : statement) :: rest -> (
      match s.shape with
      | Let { pattern; bound } ->
        (* Roc's Can puts a declaration's own pattern in scope before its
           right side (canonicalizeStandaloneBlockDecl, Can.zig:10048 then
           :10100): a lambda's body calls the local itself (a local
           recursive function, `let rec`); any other self-read is Roc's
           self_referential_definition error (Can.zig:8722). *)
        let inner = bind_pattern scope pattern in
        walk inner bound;
        walk_statements inner rest
      | Var { variable; initial } ->
        walk scope initial;
        if List.exists (fun b -> b.roc_spelling = variable) scope then var_shadow_refusals := (at s, Refusal.Var_shadows_var variable) :: !var_shadow_refusals;
        Hashtbl.replace versions s.id s.id;
        walk_statements (bind scope s variable) rest
      | Assign { variable; assigned } ->
        walk scope assigned;
        read ~at_node:s ~assignment:true scope variable;
        (match List.find_opt (fun b -> b.roc_spelling = variable) scope with
         | Some b -> Hashtbl.replace versions b.bound_at.id s.id
         | None -> ());
        walk_statements scope rest
      | For { item; items; body } ->
        walk scope items;
        let loop = start_loop scope body in
        walk (bind_pattern scope item) body;
        (* After a fold, the var's version is the `for`'s own. *)
        finish_loop s ~after:s.id loop;
        walk_statements scope rest
      | While { condition; body } ->
        (* The condition reads each round's value: the body's entry. *)
        let loop = start_loop scope body in
        walk scope condition;
        walk scope body;
        (* After the loop, the last round's: the body's entry too. *)
        finish_loop s ~after:body.id loop;
        walk_statements scope rest
      | _ ->
        List.iter (walk scope) (statement_parts s);
        walk_statements scope rest)
  in
  walk (List.fold_left (fun scope p -> bind_pattern scope p) [] parameters) body;
  { var_shadow_refusals = List.rev !var_shadow_refusals; ocaml_spellings = !spellings; roc_reads = !roc_reads; var_versions = !var_versions; vars_at_loops = !vars_at_loops; walk_answers = List.rev !walk_answers }

(* A definition's OCaml name at module level, as `definition` writes it:
   a nominal type's function by names.txt (none when it names none, which
   `definition` refuses), else the module-keyed rename, else its own. *)
let top_level_name environment (d : definition) =
  match String.rindex_opt d.definition_name '.' with
  | Some at ->
    let type_name = String.sub d.definition_name 0 at
    and base = String.sub d.definition_name (at + 1) (String.length d.definition_name - at - 1) in
    nominal_function environment (environment.module_name ^ "." ^ type_name) base
  | None -> Some (function_name environment ~module_name:environment.module_name d.definition_name)

(* A definition's text after its `let` or `and`: its name, its parameters
   with their annotated types, its result type, its body. Every
   definition starts from a fresh `definition_state`, so nothing carries
   from the one before. A var `name_resolution` refuses (Var_shadows_var)
   is refused beside the definition's other refusals, which its
   translation still collects, and the definition then gives no text. Its
   OCaml names are held by the names check (docs/PLAN.md, "Checking the
   emitted OCaml"), never here. *)
let definition environment (d : definition) =
  environment.current_definition <- fresh_definition_state ();
  (* An annotated function's annotation names the types its vars' initial
     values are read by. *)
  (match (d.definition_value.shape, d.annotation) with
   | Lambda _, Some a -> environment.current_definition.annotation_types <- annotation_type_names a
   | _ -> ());
  environment.current_definition.var_renames <- definition_var_renames environment d;
  (* Roc's scoping of the definition, walked once (`name_resolution`). *)
  let resolution = name_resolution environment d in
  environment.current_definition.ocaml_spellings <- resolution.ocaml_spellings;
  environment.current_definition.roc_reads <- resolution.roc_reads;
  environment.current_definition.let_values <- let_values d.definition_value;
  environment.current_definition.var_versions <- resolution.var_versions;
  environment.current_definition.vars_at_loops <- resolution.vars_at_loops;
  (* The walk held to Roc's own Can (docs/PLAN.md, "Roc's own scoping as
     the Roc side"): a read it binds otherwise is refused, naming both. *)
  Option.iter
    (fun (held : Can_bindings.held_module) ->
      List.iter
        (fun why -> Refusal.refuse environment.refusals (Walk_binding_differs why) d.definition_value)
        (Can_bindings.disagreements held.bindings ~top_level:held.top_level resolution.walk_answers))
    environment.roc_can_scopes;
  let vars_shadow = resolution.var_shadow_refusals <> [] in
  List.iter (fun (bound_at, kind) -> Refusal.refuse environment.refusals kind bound_at) resolution.var_shadow_refusals;
  let* name, rename_note =
    match String.rindex_opt d.definition_name '.' with
    | Some _ -> (
      (* A nominal type's function: names.txt names it. *)
      match top_level_name environment d with
      | Some name -> Some (name, "")
      | None -> refuse environment d.definition_value Nominal_function)
    | None ->
      let key = environment.module_name ^ "." ^ d.definition_name in
      if Names.is_renamed environment.names key then Some (fst (Names.value environment.names key), "")
      else Option.map (fun (_, note) -> (fst (Names.value environment.names d.definition_name), note)) (bound_name environment d.definition_value d.definition_name)
  in
  (* The name as the `let` binds it; the notes keep its plain spelling. *)
  let bound = Provenance.emit ~provenance:(Module_value (environment.module_name ^ "." ^ d.definition_name)) name in
  let lines = match d.definition_span with Some s -> s.stop.line - s.start.line + 1 | None -> 0 in
  let is_function = match d.definition_value.shape with Lambda _ -> true | _ -> false in
  let notes =
    rename_note
    ^ (if is_function && lines > long_function_lines then
         marker environment "long-function" d.definition_value (Printf.sprintf "%d lines" lines)
       else "")
    ^
    let depth = nesting d.definition_value in
    if depth > deep_nesting_levels then
      marker environment "deep-nesting" d.definition_value (Printf.sprintf "blocks %d deep" depth)
    else ""
  in
  let translated =
  match (d.definition_value.shape, Option.map (fun (a : type_expression) -> a.shape) d.annotation) with
  | Lambda { parameters; body }, Some (Type_function { parameters = parameter_types; result })
    when List.length parameters = List.length parameter_types ->
    let parameter (p : pattern) parameter_type =
      let parameter_type = type_text environment parameter_type in
      let p = pattern ?expected:parameter_type environment p in
      let* p = p in
      let* parameter_type = parameter_type in
      Some (Printf.sprintf "(%s : %s)" p parameter_type)
    in
    (* A record parameter that is labelled arguments (named_arguments.ml). *)
    let labelled_at =
      Named_arguments.parameter environment.named_arguments ~module_name:environment.module_name ~function_name:d.definition_name
    in
    let labelled (p : pattern) =
      match p.shape with
      | Record_pattern fields ->
        let roc_type =
          match Option.bind (Option.bind p.span (Checked_types.pattern_type environment.types)) (record_alias environment) with
          | Some r -> r.roc_name
          | None -> ""
        in
        let* labelled =
          all
            (List.map
               (fun (label, bound) ->
                 let* bound = pattern environment bound in
                 Some ("~" ^ field_name environment ~roc_type label ^ ":" ^ parenthesized bound))
               fields)
        in
        Some (String.concat " " labelled)
      | _ -> None
    in
    let parameters_read =
      all (List.mapi (fun index (p, t) -> if labelled_at = Some index then labelled p else parameter p t) (List.combine parameters parameter_types))
    in
    (* A parameter's name in a suggested signature: its own, or for a
       destructured one its type's (`lines` for a Lines). *)
    let parameter_names =
      List.map2
        (fun (p : pattern) (t : type_expression) ->
          match (p.shape, t.shape) with
          | Binding n, _ -> fst (Names.value environment.names n)
          | _, (Type_name n | Type_apply { constructor = n; _ }) ->
            Names.snake_case (match String.rindex_opt n '.' with Some at -> String.sub n (at + 1) (String.length n - at - 1) | None -> n)
          | _ -> "record")
        parameters parameter_types
    in
    let triage =
      String.concat ""
        (List.mapi
           (fun index (p, t) -> if labelled_at = Some index then "" else record_parameter_notes environment d ~function_name:name ~index p t ~parameter_names)
           (List.combine parameters parameter_types))
    in
    (* The raising form (faults.ml): a raising function gives its Try's Ok
       type; a catching one keeps its Try, its body giving the Ok type. *)
    let fault_key = environment.module_name ^ "." ^ d.definition_name in
    let in_raising_form = Faults.is_raising_form environment.faults fault_key in
    environment.current_definition.in_raising_form <- in_raising_form;
    let ok_type = Option.map (type_text environment) (Faults.raising_form_ok_type environment.faults fault_key) in
    let result = match Faults.raising_ok_type environment.faults fault_key with Some ok -> type_text environment ok | None -> type_text environment result in
    (* The exception only where a `return` or `?` sits in a loop; elsewhere
       the result position carries them (`let*`, and `return` as a value). *)
    let in_a_loop = loop_needs_return body in
    (* A call back into the function's own recursion group: itself, or a
       function that calls it again. *)
    let group =
      Option.value ~default:[ d.definition_name ]
        (List.find_opt (List.mem d.definition_name) environment.recursion_groups)
    in
    (* The result position carries `?`, `return` and `while` loops (as local
       functions) with no exception; a trial says whether it carries this
       body. Where it can't, a `return` or `?` in a loop takes the
       Early_return exception, refused only where a recursive call is truly
       in tail position, a tail call the handler would cost. *)
    environment.current_definition.parameter_types <- lambda_parameter_types environment body;
    let probe_refusals =
      (* The trial runs on a copy of the definition's state, so the names
         and loop counts it takes never reach the real run below. *)
      let probe = { environment with refusals = Refusal.collector (); current_definition = { environment.current_definition with var_modes = []; try_names = []; loop_count = 0 } } in
      ignore (tail probe body);
      List.map (fun (r : Refusal.t) -> r.kind) (Refusal.all probe.refusals)
    in
    let carried_by_tail = probe_refusals = [] in
    (* A `?` the result position can't hoist and keep Roc's order
       (hoist's Hoist_breaks_order), or a `return` outside a result position
       (`x = match m { Err(_) => return Ok(flow), ... }`, which only the
       exception form has a handler for), takes the exception form too,
       loop or not. *)
    let reorders =
      probe_refusals <> [] && List.for_all (fun k -> k = Refusal.Hoist_breaks_order || k = Refusal.Return_without_handler) probe_refusals
    in
    let exception_mode = (not in_raising_form) && ((in_a_loop && not carried_by_tail) || reorders) in
    (* The raising form's `return` outside a result position, of no Err,
       takes the Early_return of the Ok type (faults.ml decides). *)
    let fault_handler = in_raising_form && Faults.takes_early_return ~scope:[] ~enter:result_block_modes ~carries:loop_carries body in
    let tail_recursive =
      List.exists
        (fun (e : expression) ->
          match e.shape with
          | Call { callee = { shape = Variable n; _ }; _ } ->
            (n.qualifier = None && List.mem n.base group)
            || (match Module_report.own_name environment.module_name n with Some own -> List.mem own group | None -> false)
          | _ -> false)
        (body_result_positions body).given
    in
    let* () = if (exception_mode || fault_handler) && tail_recursive then refuse environment d.definition_value Self_call_with_return else Some () in
    let parameters = parameters_read in
    environment.current_definition.has_return <- exception_mode || fault_handler;
    let body_text = if exception_mode then expression environment body else tail environment body in
    let returns = environment.current_definition.has_return in
    let* parameters = parameters in
    let* result = result in
    let* body_text = body_text in
    let body_text =
      if returns then
        marker environment "return-exception" d.definition_value "early returns raise the function's Early_return"
        ^
        let value = Provenance.generated "value" in
        let early = match ok_type with Some (Some ok) -> ok | _ -> result in
        Printf.sprintf "let exception Early_return of %s in\ntry\n%s\nwith Early_return %s -> %s" early body_text value.binder value.read
      else body_text
    in
    let* body_text =
      match ok_type with
      | Some None -> None
      | _ when Faults.is_catching environment.faults fault_key ->
        (* A catching host: a Fault raised inside is its Error (faults.ml). *)
        let value = Provenance.generated "value" and error = Provenance.generated "error" in
        Some (Printf.sprintf "(match (%s) with %s -> Ok %s | exception Fault %s -> Error %s)" body_text value.binder value.read error.binder error.read)
      | _ -> Some body_text
    in
    Some (notes ^ triage, Printf.sprintf "%s %s : %s =\n%s" bound (String.concat " " parameters) result body_text)
  | Lambda _, _ -> refuse environment d.definition_value Unannotated_function
  | _, annotation ->
    let annotation = Option.map (fun a -> type_text environment { (Option.get d.annotation) with shape = a }) annotation in
    let value = expression environment d.definition_value in
    let* value = value in
    let typed =
      match annotation with
      | Some (Some t) -> Some (" : " ^ t)
      | Some None -> None
      | None -> Some ""
    in
    let* typed = typed in
    Some (notes, Printf.sprintf "%s%s = %s" bound typed value)
  in
  if vars_shadow then None else translated
