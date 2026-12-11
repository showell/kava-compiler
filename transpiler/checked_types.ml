(* roc-types' output (format 1 or 2, in roc-types' FORMAT.md): for each
   module an app reaches, the checker's type of each expression and pattern,
   by span. Where several nodes share a span the outermost comes first.
   Format 2's binding records (`l`, `r`) are can_bindings.ml's; here they
   are passed over. *)

type category = Expression | Pattern

type record = {
  category : category;
  tag : string;  (** the checker's kind: `e_call`, `e_num`, `assign` *)
  span : Span.t option;
  type_text : string;  (** as the checker writes it: `List(U8), U64 -> U8`; parsed at the join *)
}

type module_types = { path : string; records : record list }

type t = { roc_version : string; modules : module_types list }

let record_of path fields =
  match fields with
  | [ "t"; category; tag; line; column; end_line; end_column; checked_type ] ->
    let category =
      match category with
      | "expr" -> Expression
      | "pat" -> Pattern
      | other -> Tool_output.malformed "%s: an unknown category %S" path other
    in
    {
      category;
      tag;
      span = Tool_output.span_fields ~line ~column ~end_line ~end_column;
      type_text = Tool_output.unescape checked_type;
    }
  | _ -> Tool_output.malformed "%s: not a type line: %s" path (String.concat "\t" fields)

let read path =
  match Tool_output.read_lines path with
  | [] -> Tool_output.malformed "%s is empty" path
  | header :: rest ->
    let roc_version =
      match String.split_on_char ' ' header with
      | _ :: "2" :: _ -> Tool_output.header_version ~expected_words:[ "roc-types"; "2" ] header
      | _ -> Tool_output.header_version ~expected_words:[ "roc-types"; "1" ] header
    in
    let rec modules current rows lines =
      let finished () =
        match current with
        | None -> []
        | Some module_path -> [ { path = module_path; records = List.rev_map (record_of module_path) rows } ]
      in
      match lines with
      | [] -> finished ()
      | line :: more when String.length line >= 3 && String.sub line 0 3 = "== " ->
        finished () @ modules (Some (String.sub line 3 (String.length line - 3))) [] more
      | line :: more ->
        if current = None then Tool_output.malformed "%s: a row before any `==` line" path;
        let fields = String.split_on_char '\t' line in
        (match fields with
         | ("l" | "r") :: _ -> modules current rows more
         | _ -> modules current (fields :: rows) more)
    in
    { roc_version; modules = modules None [] rest }

(* The records of the module at [path]. roc-types can list a module more
   than once (once for each module that reaches it); the copies must agree. *)
let records_for t path =
  match List.filter (fun m -> String.equal m.path path) t.modules with
  | [] -> Tool_output.malformed "roc-types gave no types for %s" path
  | first :: others ->
    List.iter
      (fun other ->
        if other.records <> first.records then
          Tool_output.malformed "roc-types gave %s twice, with different types" path)
      others;
    first.records

(* The join: each span's types, parsed once here, outermost first.
   [expression_type] answers the outermost expression's type at exactly
   that span. A type that doesn't parse stops the run. [converted] is applied
   to each type once parsed (main.ml's: the cut-over shapes' renames). *)
type typed = { typed_category : category; checked : Checked_type.t }

type index = (Span.t, typed list) Hashtbl.t

let index ?(converted = Fun.id) records : index =
  let table = Hashtbl.create 4096 in
  List.iter
    (fun record ->
      match record.span with
      | None -> ()
      | Some span ->
        let checked =
          try converted (Checked_type.parse record.type_text)
          with Checked_type.Unparsed why -> Tool_output.malformed "a checked type that doesn't parse: %s" why
        in
        let before = Option.value (Hashtbl.find_opt table span) ~default:[] in
        Hashtbl.replace table span (before @ [ { typed_category = record.category; checked } ]))
    records;
  table

let expression_type (index : index) span =
  match Hashtbl.find_opt index span with
  | None -> None
  | Some typed -> List.find_map (fun t -> if t.typed_category = Expression then Some t.checked else None) typed
let pattern_type (index : index) span =
  match Hashtbl.find_opt index span with
  | None -> None
  | Some typed -> List.find_map (fun t -> if t.typed_category = Pattern then Some t.checked else None) typed
