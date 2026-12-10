(* Named arguments: a record parameter that is labelled arguments in
   disguise becomes OCaml's labelled arguments, decided once for the run.

   Roc names a function's arguments by passing one record and destructuring
   it (`operand_spelled = |{ at, operand }| ...`, called as
   `operand_spelled({ at: state, operand: tree })`); the translation kept
   the record, its type and its literals. The hand cleanup made every such
   function take labelled arguments (`~start ~operand`), and that is what
   this decides: a parameter becomes labelled arguments when

   - its pattern is a record pattern of one field or more, each binding a
     name or `_`,
     and its field names are no pair (port/pairs.txt has its own rule);
   - its function is in a module the run translates (not a cut-over one)
     and is no entry point, which code outside the run calls;
   - the function is only ever called, never read as a value, and it is
     called at least once;
   - every call passes, in that position, a record literal (no `..base`)
     with exactly the pattern's fields.

   Then the definition takes `~label:pattern` for each field, and every call
   passes `~label:value`, the operands still bound to lets in source order
   where two may raise (translate.ml's in_source_order). The labels are the
   record's field names, as translated (names.txt applies); a better name
   is the rename report's to give. `decide` is the one entry; translate.ml
   asks `parameter` at a definition and `at_call` at a call. *)

open Syntax

type t = { converted : ((string * string) * int) list  (** (module, function) and the parameter's index *) }

let empty = { converted = [] }

(* A record pattern's field names, when it is plain: at least one field (no
   labels would make the function a value, run when its module loads: Roc's
   `|{}|`, as roc-ast reads it, is a record pattern of no fields), and
   every field binds a name or `_`. *)
let plain_fields (p : pattern) =
  match p.shape with
  | Record_pattern fields when fields <> [] && List.for_all (fun (_, (b : pattern)) -> match b.shape with Binding _ | Wildcard -> true | _ -> false) fields ->
    Some (List.sort compare (List.map fst fields))
  | _ -> None

(* [definitions]: the run's reached definitions with their modules;
   [entries]: port/entry_points.txt's (module, function) pairs; [pairs]:
   the field-name sets port/pairs.txt makes pairs. *)
let decide ~(definitions : (string * definition) list) ~cut_over ~entries ~pairs =
  let calls = Hashtbl.create 64 and as_values = Hashtbl.create 64 in
  let rec walk (e : expression) =
    match e.shape with
    | Call { callee = { shape = Variable { qualifier = Some q; base }; _ }; arguments } ->
      Hashtbl.replace calls (q, base) (arguments :: Option.value (Hashtbl.find_opt calls (q, base)) ~default:[]);
      List.iter walk arguments
    | Variable { qualifier = Some q; base } -> Hashtbl.replace as_values (q, base) ()
    | Block statements -> List.iter (fun s -> List.iter walk (statement_parts s)) statements
    | _ -> List.iter walk (parts e)
  in
  List.iter (fun (_, d) -> walk d.definition_value) definitions;
  let sorted_pairs = List.map (List.sort compare) pairs in
  let converted =
    List.concat_map
      (fun (m, d) ->
        let key = (m, d.definition_name) in
        match d.definition_value.shape with
        | Lambda { parameters; _ }
          when (not (List.mem m cut_over)) && (not (List.mem key entries)) && not (Hashtbl.mem as_values key) -> (
          match Hashtbl.find_opt calls key with
          | None -> []
          | Some made -> (
            (* One record a function: two would be two sets of labels that may collide. *)
            match
            List.concat
              (List.mapi
                 (fun index p ->
                   match plain_fields p with
                   | Some fields when not (List.mem fields sorted_pairs) ->
                     let literal_with_fields (arguments : expression list) =
                       match List.nth_opt arguments index with
                       | Some { shape = Record { base = None; fields = given }; _ } ->
                         List.sort compare (List.map (fun (f : field_value) -> f.label) given) = fields
                       | _ -> false
                     in
                     if List.for_all literal_with_fields made then [ (key, index) ] else []
                   | _ -> [])
                 parameters)
            with
            | first :: _ -> [ first ]
            | [] -> []))
        | _ -> [])
      definitions
  in
  { converted }

(* The index of [function_name]'s parameter that is labelled arguments. *)
let parameter t ~module_name ~function_name = List.assoc_opt (module_name, function_name) t.converted

(* The same, for a call of [n]. *)
let at_call t (n : name) = match n.qualifier with Some q -> List.assoc_opt (q, n.base) t.converted | None -> None
