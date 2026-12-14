(* A module's OCaml: a header, `open Roc` when it names the support
   library (names_library), its types as one recursive
   group, then its definitions callees first, `let rec` where a function
   calls itself and `let rec ... and ...` for mutual recursion. A definition
   named in port/fragments.txt is that file's text, under a marker. *)

open Syntax

(* port/fragments.txt: one `Module.function = fragments/<name>.ml` a line,
   the path from port/. *)
let read_fragments ~port_folder =
  let path = Filename.concat port_folder "fragments.txt" in
  List.filter_map
    (fun line ->
      let line = String.trim line in
      if line = "" || line.[0] = '#' then None
      else
        match String.split_on_char ' ' line with
        | [ name; "="; file ] ->
          let text = In_channel.with_open_bin (Filename.concat port_folder file) In_channel.input_all in
          Some (name, (file, String.trim text))
        | _ -> Tool_output.malformed "%s: not `Module.function = fragments/<name>.ml`: %S" path line)
    (Tool_output.read_lines path)

(* The module's own type names a type mentions. *)
let rec types_named module_name (t : type_expression) =
  let own name =
    let prefix = module_name ^ "." in
    let n = String.length prefix in
    if String.length name > n && String.sub name 0 n = prefix then [ String.sub name n (String.length name - n) ] else []
  in
  match t.shape with
  | Type_name name -> own name
  | Type_apply { constructor; arguments } -> own constructor @ List.concat_map (types_named module_name) arguments
  | Type_function { parameters; result } -> List.concat_map (types_named module_name) (result :: parameters)
  | Type_record fields -> List.concat_map (fun f -> types_named module_name f.field_type) fields
  | Type_tag_union tags -> List.concat_map (fun t -> List.concat_map (types_named module_name) t.payload_types) tags
  | Type_tuple items -> List.concat_map (types_named module_name) items
  | Type_variable _ | Unread_type _ -> []

(* The types, each group of mutually recursive ones as one `type ... and`,
   the types a group names before it: OCaml refuses two record types of one
   group that share a field name, so a group is never bigger than it must be. *)
let type_groups (m : roc_module) texts =
  let graph =
    List.map
      (fun (d : type_declaration) ->
        (d.type_name, List.sort_uniq compare (types_named m.module_name d.definition)))
      m.type_declarations
  in
  let text_of = List.combine (List.map (fun (d : type_declaration) -> d.type_name) m.type_declarations) texts in
  String.concat ""
    (List.map
       (fun component ->
         "type " ^ String.concat "\n\nand " (List.map (fun name -> List.assoc name text_of) component) ^ "\n\n")
       (Module_report.components graph))

(* The support library's modules (roc_builtins/, the `roc` library, wrapped as
   `Roc`). test/test_transpiler.ml holds this list to roc_builtins/'s files. *)
let library_modules = [ "Crash"; "F32"; "F64"; "Float_math"; "I32"; "I64"; "Rbox"; "Rbuilder"; "Rdict"; "Rlist"; "Rset"; "Rstr"; "Rtry"; "Rtuple"; "Try_syntax"; "U32"; "U64"; "U8" ]

(* Whether OCaml [text] names a library module: its name then `.`, not
   inside a longer name or path (`Kava_rlist.`, `X.Rlist.`). A module whose
   text names none gets no `open Roc`, which OCaml would call unused
   (warning 33, an error here): KavaTokens, whose one type is Lexer's
   fields, and KavaTypingSyntax, of which the reader reaches nothing. *)
let names_library text =
  let is_name_char c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '\'' | '.' -> true | _ -> false in
  let names_at at m =
    let n = String.length m in
    at + n < String.length text && String.sub text at n = m && text.[at + n] = '.' && (at = 0 || not (is_name_char text.[at - 1]))
  in
  let rec from at = at < String.length text && (List.exists (names_at at) library_modules || from (at + 1)) in
  from 0

let module_text ?derived (environment : Translate.environment) ~roc_name ~fragments (m : roc_module) =
  let types = List.map (Translate.type_declaration environment) m.type_declarations in
  let definition (d : definition) =
    match List.assoc_opt (m.module_name ^ "." ^ d.definition_name) fragments with
    | Some (file, text) ->
      Some
        ( Translate.marker environment "fragment" d.definition_value ("hand-written in port/" ^ file),
          `Fragment text )
    | None -> Option.map (fun (notes, text) -> (notes, `Translated text)) (Translate.definition environment d)
  in
  let definitions = List.map (fun d -> (d.definition_name, definition d)) m.definitions in
  let types = Translate.all types in
  let complete = List.for_all (fun (_, d) -> d <> None) definitions in
  match types with
  | Some types when complete ->
    let graph = Module_report.call_graph m in
    let group component =
      let recursive =
        match component with [ single ] -> List.mem single (List.assoc single graph) | _ -> true
      in
      String.concat "\n\n"
        (List.mapi
           (fun i name ->
             match List.assoc name definitions with
             | Some (notes, `Fragment text) -> String.trim notes ^ "\n" ^ text
             | Some (notes, `Translated text) ->
               let keyword = if i > 0 then "and " else if recursive then "let rec " else "let " in
               String.trim notes ^ (if notes = "" then "" else "\n") ^ keyword ^ text
             | None -> "")
           component)
    in
    let type_group = type_groups m types in
    let body =
      type_group
      ^ Translate.fault_preamble environment
      ^ (match derived with Some text -> text ^ "\n\n" | None -> "")
      ^ String.concat "\n\n" (List.map group (Module_report.components graph))
      ^ "\n"
    in
    let opens =
      (if environment.uses_let_star || names_library body then "open Roc\n" else "")
      ^ if environment.uses_let_star then "open Try_syntax\n" else ""
    in
    Some
      ("(* Generated from " ^ roc_name
     ^ " by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the\n   transpiler, the support library or the Roc. *)\n\n" ^ opens ^ "\n" ^ body)
  | _ -> None
