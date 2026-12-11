(* Where a cut-over layer's OCaml shapes differ from its Roc's
   (port/cut_over_shapes.txt), so the generated code meets the OCaml. The
   transpiler reads a cut-over module's Roc for context; once the module is
   owned by hand its types may be better than the Roc's, and this table says
   how. Two kinds of line:

   - `Ast.Where is Lexer.TokenPlace`: a type the run declares is a cut-over
     module's type. [roc_module] drops the declaration and renames every
     written use, [checked] every checked one, before any later step reads
     them: from then on there is one type.
   - `Lexer.Token:line,column position Lexer.TokenPlace`: a cut-over record
     holds these Roc fields inside one field, of that record type.
     translate.ml reads and builds the record through that field.
   - `Ast.handler is option`: an anonymous union the transpiler names in a
     cut-over module is OCaml's option in the hand code (`catch_clause
     option`), as options.ml would have made it: Options.decide takes it
     as one. Every such line is checked: [unused] names one whose module
     the Roc source has nowhere, and main.ml ([option_lines_unmet]) stops a run
     where a line names no type its module declares or names, or, in a
     cut-over module, no option-shaped union. A line of a module the run
     translates is inert: that module's options follow options.ml's rule. *)

open Syntax

type identity = { roc_type : string; cut_over_type : string }

(* Roc's [holder] has [grouped_fields] flat; its OCaml holds them in
   [field], a [field_type]. *)
type group = { holder : string; grouped_fields : string list; field : string; field_type : string }

type t = { identities : identity list; groups : group list; option_unions : string list  (** `Ast.handler`: the named unions that are options *) }

let empty = { identities = []; groups = []; option_unions = [] }

(* `Ast` of `Ast.handler`. *)
let module_of_line qualified = match String.index_opt qualified '.' with Some at -> String.sub qualified 0 at | None -> qualified

let is_qualified name = match String.index_opt name '.' with Some at -> at > 0 && at < String.length name - 1 | None -> false

let read path =
  let qualified line name = if not (is_qualified name) then Tool_output.malformed "%s: %s is not a Module.Type: %S" path name line in
  List.fold_left
    (fun t line ->
      let line = String.trim line in
      if line = "" || line.[0] = '#' then t
      else
        match List.filter (fun w -> w <> "") (String.split_on_char ' ' line) with
        | [ roc_type; "is"; "option" ] ->
          qualified line roc_type;
          { t with option_unions = t.option_unions @ [ roc_type ] }
        | [ roc_type; "is"; cut_over_type ] ->
          qualified line roc_type;
          qualified line cut_over_type;
          { t with identities = t.identities @ [ { roc_type; cut_over_type } ] }
        | [ holder_fields; field; field_type ] -> (
          match String.split_on_char ':' holder_fields with
          | [ holder; fields ] when fields <> "" && not (List.mem "" (String.split_on_char ',' fields)) ->
            qualified line holder;
            qualified line field_type;
            { t with groups = t.groups @ [ { holder; grouped_fields = String.split_on_char ',' fields; field; field_type } ] }
          | _ -> Tool_output.malformed "%s: not `Module.Type:field,field field Module.Type`: %S" path line)
        | _ -> Tool_output.malformed "%s: not `Type is Type`, `Type is option` or `Type:fields field Type`: %S" path line)
    empty (Tool_output.read_lines path)

(* The lines that name a type the run doesn't declare, or fields a holder
   doesn't have: each a no-op, which main.ml stops on. [modules] are the
   run's; [source_modules] every Roc module of the source tree the run's
   files are in. A line of a source module the run doesn't hold (U3's, in a
   U1+U2 run) is inert, an `is option` line or an identity alike; a line of
   a module the source has nowhere (`Asst.handler`, a typo) is reported.
   [declared] is each declared record or type of the run, before the
   renames, with its fields. *)
let unused t ~modules ~source_modules ~(declared : (string * string list) list) =
  let has name = List.mem_assoc name declared in
  let is_in_run q = List.mem (module_of_line q) modules in
  let is_in_source q = is_in_run q || List.mem (module_of_line q) source_modules in
  let is_inert q = is_in_source q && not (is_in_run q) in
  List.filter_map
    (fun q -> if is_in_source q then None else Some (q ^ " is option"))
    t.option_unions
  @
  List.filter_map
    (fun i ->
        if is_inert i.roc_type || (has i.roc_type && has i.cut_over_type) then None
        else Some (i.roc_type ^ " is " ^ i.cut_over_type))
    t.identities
  @ List.filter_map
      (fun g ->
        let fields = Option.value (List.assoc_opt g.holder declared) ~default:[] in
        if has g.holder && has g.field_type && List.for_all (fun f -> List.mem f fields) g.grouped_fields then None
        else Some (g.holder ^ ":" ^ String.concat "," g.grouped_fields))
      t.groups

let renamed t name = match List.find_opt (fun i -> i.roc_type = name) t.identities with Some i -> i.cut_over_type | None -> name

(* The group of [holder] that holds [field], if any. *)
let group_holding t ~holder field = List.find_opt (fun g -> g.holder = holder && List.mem field g.grouped_fields) t.groups

(* The group of [holder] that holds exactly [fields], in any order: the one
   home of that compare (the census's answered findings, translate.ml's
   positions). *)
let group_of_fields t ~holder fields =
  let fields = List.sort compare fields in
  List.find_opt (fun g -> g.holder = holder && List.sort compare g.grouped_fields = fields) t.groups

let groups_of t ~holder = List.filter (fun g -> g.holder = holder) t.groups

(* Whether a record type is a group's field type (a position). *)
let is_group_type t name = List.exists (fun g -> g.field_type = name) t.groups

(* The types among [names] whose Roc fields the table groups: no derived
   equality may compare them field by field. *)
let holders_among t names = List.filter (fun n -> List.exists (fun g -> g.holder = n) t.groups) names

let rec checked t (c : Checked_type.t) : Checked_type.t =
  let checked = checked t in
  match c with
  | Named n -> Named (renamed t n)
  | Applied { constructor; arguments } -> Applied { constructor = renamed t constructor; arguments = List.map checked arguments }
  | Function { parameters; result } -> Function { parameters = List.map checked parameters; result = checked result }
  | Record { fields; record_is_open } -> Record { fields = List.map (fun (l, f) -> (l, checked f)) fields; record_is_open }
  | Tag_union { tags; union_is_open } -> Tag_union { tags = List.map (fun (n, ps) -> (n, List.map checked ps)) tags; union_is_open }
  | Type_variable _ as v -> v
  | Tuple items -> Tuple (List.map checked items)
  | Constrained { constrained; constraints } ->
    Constrained
      { constrained = checked constrained;
        constraints = List.map (fun (c : Checked_type.constraint_) -> { c with method_type = checked c.method_type }) constraints }

(* The written types of one module, each name qualified as the module writes
   it, through [rename] (a qualified name to the name to write). *)
let rec written ~rename ~module_name (e : type_expression) : type_expression =
  let written = written ~rename ~module_name in
  let name n =
    let q = Equality.qualify ~module_name n in
    let r = rename q in
    if r <> q then r else n
  in
  let shape =
    match e.shape with
    | Type_name n -> Type_name (name n)
    | Type_apply { constructor; arguments } -> Type_apply { constructor = name constructor; arguments = List.map written arguments }
    | Type_function { parameters; result } -> Type_function { parameters = List.map written parameters; result = written result }
    | Type_record fields -> Type_record (List.map (fun (f : record_field_type) -> { f with field_type = written f.field_type }) fields)
    | Type_tag_union tags -> Type_tag_union (List.map (fun g -> { g with payload_types = List.map written g.payload_types }) tags)
    | Type_tuple items -> Type_tuple (List.map written items)
    | (Type_variable _ | Unread_type _) as s -> s
  in
  { e with shape }

(* An expression with every annotation statement inside it rewritten. *)
let rec expression ~rename ~module_name (e : expression) : expression =
  let ex = expression ~rename ~module_name in
  let shape =
    match e.shape with
    | (Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _) as s -> s
    | String_literal parts -> String_literal (List.map (function Text _ as p -> p | Interpolation i -> Interpolation (ex i)) parts)
    | Call { callee; arguments } -> Call { callee = ex callee; arguments = List.map ex arguments }
    | Method_call c -> Method_call { c with receiver = ex c.receiver; arguments = List.map ex c.arguments }
    | Field_access f -> Field_access { f with record = ex f.record }
    | Binary b -> Binary { b with left = ex b.left; right = ex b.right }
    | Not x -> Not (ex x)
    | Negate x -> Negate (ex x)
    | Tuple items -> Tuple (List.map ex items)
    | Parenthesized x -> Parenthesized (ex x)
    | If { condition; then_branch; else_branch } -> If { condition = ex condition; then_branch = ex then_branch; else_branch = Option.map ex else_branch }
    | Match { scrutinee; branches } ->
      Match { scrutinee = ex scrutinee; branches = List.map (fun b -> { b with guard = Option.map ex b.guard; body = ex b.body }) branches }
    | Lambda l -> Lambda { l with body = ex l.body }
    | Block statements -> Block (List.map (statement ~rename ~module_name) statements)
    | Record { base; fields } -> Record { base = Option.map ex base; fields = List.map (fun f -> { f with value = ex f.value }) fields }
    | List_literal items -> List_literal (List.map ex items)
    | Try_or_return x -> Try_or_return (ex x)
    | Return_expression x -> Return_expression (ex x)
    | Crash x -> Crash (ex x)
  in
  { e with shape }

and statement ~rename ~module_name (s : statement) : statement =
  let ex = expression ~rename ~module_name in
  let shape =
    match s.shape with
    | Let l -> Let { l with bound = ex l.bound }
    | Var v -> Var { v with initial = ex v.initial }
    | Assign a -> Assign { a with assigned = ex a.assigned }
    | Return x -> Return (ex x)
    | While { condition; body } -> While { condition = ex condition; body = ex body }
    | For f -> For { f with items = ex f.items; body = ex f.body }
    | Annotation a -> Annotation { a with annotation = written ~rename ~module_name a.annotation }
    | Expression_statement x -> Expression_statement (ex x)
    | Unread_statement _ as u -> u
  in
  { s with shape }

let module_of qualified = String.sub qualified 0 (String.index qualified '.')

(* The `is option` lines that name no union the run can make an option:
   no type [named_in] gives for the module (its declared and named types),
   or, in a cut-over module, none [is_option] calls option-shaped. *)
let option_lines_unmet t ~cut_over ~named_in ~is_option =
  List.filter
    (fun q ->
      let m = module_of q in
      let base = String.sub q (String.length m + 1) (String.length q - String.length m - 1) in
      (not (List.mem base (named_in m))) || (List.mem m cut_over && not (is_option q)))
    t.option_unions

(* A module as the cut-over OCaml has it: a type the table renames is not
   declared, every use of it is the cut-over type's, and the module imports
   the cut-over module of each identity it used. *)
let roc_module t (m : roc_module) : roc_module =
  let module_name = m.module_name in
  let used = ref [] in
  let rename q =
    let r = renamed t q in
    if r <> q && not (List.mem r !used) then used := r :: !used;
    r
  in
  let own_renamed (d : type_declaration) = renamed t (module_name ^ "." ^ d.type_name) <> module_name ^ "." ^ d.type_name in
  let rewritten =
    {
      m with
      type_declarations =
        List.filter_map
          (fun (d : type_declaration) -> if own_renamed d then None else Some { d with definition = written ~rename ~module_name d.definition })
          m.type_declarations;
      definitions =
        List.map
          (fun (d : definition) ->
            { d with annotation = Option.map (written ~rename ~module_name) d.annotation; definition_value = expression ~rename ~module_name d.definition_value })
          m.definitions;
    }
  in
  let needed = List.filter (fun i -> i <> module_name && not (List.mem i m.imports)) (List.sort_uniq compare (List.map module_of !used)) in
  { rewritten with imports = m.imports @ needed }

(* Whether OCaml source [text] declares a type named [name]: a line that
   starts `type` or `and`, then any type parameters (`'a`, `('a, 'b)`),
   then the name, then ` =` or the line's end. A type the transpiler names
   in a cut-over module (an anonymous union or record) must be one the
   module's hand-owned OCaml still declares, or the generated code would
   name a type that is gone (main.ml refuses the run). *)
let declares_type text name =
  let after prefix line =
    let n = String.length prefix in
    if String.length line >= n && String.sub line 0 n = prefix then Some (String.sub line n (String.length line - n)) else None
  in
  let rec skip_parameters rest =
    let rest = String.trim rest in
    if rest = "" then rest
    else if rest.[0] = '\'' then
      match String.index_opt rest ' ' with Some at -> skip_parameters (String.sub rest at (String.length rest - at)) | None -> ""
    else if rest.[0] = '(' && String.length rest > 1 && rest.[1] = '\'' then
      match String.index_opt rest ')' with Some at -> skip_parameters (String.sub rest (at + 1) (String.length rest - at - 1)) | None -> ""
    else rest
  in
  List.exists
    (fun line ->
      let line = String.trim line in
      match (match after "type " line with Some rest -> Some rest | None -> after "and " line) with
      | None -> false
      | Some rest -> (
        let rest = skip_parameters (match after "nonrec " (String.trim rest) with Some r -> r | None -> rest) in
        match after name rest with Some tail -> String.trim tail = "" || (String.trim tail).[0] = '=' | None -> false))
    (String.split_on_char '\n' text)

(* The types generated code can name, each qualified (`Ast.Program`): those
   [roots] name, each root a type and the module it is written in, and every
   type the declaration of one of them names in turn, to a fixed point.
   [declaration_of] gives a qualified type's module and definition. The
   roots are the targets' own declarations and annotations and the
   annotations of the cut-over functions they call (main.ml), so only those
   of a cut-over module's types must still be declared by its hand OCaml
   ([declares_type]): a type the run names inside the parser's own functions
   (Parser.assigning_error), which U3 reaches through `Parser.program_of`,
   is no type U3's code can write. The roots are top-level annotations
   only: an inner `x : Ast.Foo` in a target's body is none, so a hand
   module that lacks Ast.Foo fails as an OCaml build error, not as
   main.exe's early, named one. *)
let nameable_types ~declaration_of (roots : (string * type_expression) list) =
  let seen = Hashtbl.create 64 in
  let order = ref [] in
  let rec visit ~module_name (t : type_expression) =
    let visit_all = List.iter (visit ~module_name) in
    let name n =
      let q = Equality.qualify ~module_name n in
      if String.contains q '.' && not (Hashtbl.mem seen q) then begin
        Hashtbl.replace seen q ();
        order := q :: !order;
        match declaration_of q with Some (m, definition) -> visit ~module_name:m definition | None -> ()
      end
    in
    match t.shape with
    | Type_name n -> name n
    | Type_apply { constructor; arguments } ->
      name constructor;
      visit_all arguments
    | Type_function { parameters; result } -> visit_all (parameters @ [ result ])
    | Type_record fields -> visit_all (List.map (fun (f : record_field_type) -> f.field_type) fields)
    | Type_tag_union tags -> visit_all (List.concat_map (fun (g : tag_type) -> g.payload_types) tags)
    | Type_tuple items -> visit_all items
    | Type_variable _ | Unread_type _ -> ()
  in
  List.iter (fun (module_name, t) -> visit ~module_name t) roots;
  List.rev !order

(* Whether generated code can name a declared type of [module_name]: any of
   a module the run translates, and of a cut-over one only those
   [nameable_types] gives. *)
let is_nameable ~cut_over ~nameable module_name qualified = (not (List.mem module_name cut_over)) || List.mem qualified nameable
