(* A program's type aliases, scanned and resolved. Roc oracle:
   KavaTypingAliases' scanned_in, expansion and resolved_in. *)

open Kava_types

type t = { resolved_by_name : (string, shape) Hashtbl.t; declaration_flags : bool array }

(* An alias as written, its type not yet resolved, by its name's token. *)
type written = { name : string; shape : shape; name_index : Tokens.index }

let ( let* ) = Result.bind

let kind_at tokens at = (Tokens.get tokens at).Lexer.kind

(* Whether the token at [at] exists and stands on the line of the one before
   it; past the end, no token does (the Roc's `tokens.get`). *)
let is_on_line tokens (at : Tokens.index) : bool = (at :> int) < Tokens.count tokens && (Tokens.get tokens at).before = Lexer.Same_line

let is_punct tokens at text : bool = match kind_at tokens at with Lexer.Punct p -> String.equal p text | _ -> false

let alias_name_at tokens at =
  let is_assigned : bool = is_on_line tokens (Tokens.plus at 2) && is_punct tokens (Tokens.plus at 2) "=" in
  let is_typed : bool = match kind_at tokens at with Lexer.Name "type" -> true | _ -> false in
  match kind_at tokens (Tokens.next at) with
  | Lexer.Name word when is_typed && is_assigned && is_on_line tokens (Tokens.next at) ->
    if Reader_words.is_infix_word word then None else Some word
  | _ -> None

let is_builtin_name name : bool = match name with "number" | "i32" | "i64" | "string" | "boolean" | "bigint" -> true | _ -> false

(* The bracket depth after the token [kind], as the Roc's scan counts it. *)
let depth_after (kind : Lexer.token_kind) depth =
  match kind with
  | Punct ("(" | "[" | "{") | Template_head _ -> depth + 1
  | Punct (")" | "]" | "}") | Template_tail _ -> max 0 (depth - 1)
  | _ -> depth

(* Why [owner]'s expansion meets an alias already open on the way in:
   [open_newest_first] holds the open aliases, [owner] last. *)
let names_itself owner open_newest_first =
  let through = match List.rev open_newest_first with _ :: rest -> rest | [] -> [] in
  let how = match through with [] -> "" | _ -> ", through " ^ String.concat " and " (Long_lists.map (fun step -> "`" ^ step ^ "`") through) in
  String.concat " "
    [ "type: the alias `" ^ owner ^ "` names itself" ^ how ^ ":"; "an alias is exactly its definition, so it can't hold itself:";
      "write the inner type out, or declare a class for it" ]

let names_no_type owner name =
  String.concat " "
    [ "type: the alias `" ^ owner ^ "` names `" ^ name ^ "`,"; "which is no type of this program:";
      "declare `type " ^ name ^ " = <type>;` or `class " ^ name ^ "`,"; "or name a type it declares" ]

(* A union's payload field of a type no union may hold yet. *)
let payload_not_scalar union_name tag field_name found =
  Refusal_kinds.said Unbuilt @@ String.concat " "
    [ "the union `" ^ union_name ^ "`'s variant \"" ^ tag ^ "\" has the field `" ^ field_name ^ "` of type `"
      ^ spelling found ^ "`,"; "and a union's fields are numbers, i32s, i64s or booleans for now:"; "keep the " ^ spelling found ^ " beside the union instead" ]

(* What an expansion reads: the aliases as written by name, the classes, and
   each alias already expanded (a success alone is kept: it reaches no
   cycle, so it is the same whichever alias reached it). *)
type expanding = { written_by_name : (string, written) Hashtbl.t; classes : (string, unit) Hashtbl.t; expanded : (string, shape) Hashtbl.t }

(* [shape] with every alias it names written out, or why it can't be. The
   open path is tested before the memo is read, so a cycle's text is the
   Roc's. *)
(* The aliases open on the path: newest first, as a cycle's text names
   them, and as a set, so whether one is open is no scan of the path. *)
module Names = Set.Make (String)

type open_path = { newest_first : string list; names : Names.t }

let opened name path = { newest_first = name :: path.newest_first; names = Names.add name path.names }

let rec expansion expanding ~owner ~open_path shape =
  match shape with
  | Instance name ->
    if Names.mem name open_path.names then Error (names_itself owner open_path.newest_first)
    else (
      match Hashtbl.find_opt expanding.written_by_name name with
      | Some alias -> (
        match Hashtbl.find_opt expanding.expanded name with
        | Some found -> Ok found
        | None ->
          let* found = expansion expanding ~owner ~open_path:(opened name open_path) alias.shape in
          Hashtbl.replace expanding.expanded name found;
          Ok found)
      | None -> if Hashtbl.mem expanding.classes name then Ok shape else Error (names_no_type owner name))
  | Array_of inner ->
    let* item = expansion expanding ~owner ~open_path inner in
    Ok (Array_of item)
  | Record fields ->
    let rec each expanded_newest_first = function
      | [] -> Ok (Record (List.rev expanded_newest_first))
      | (field_name, field) :: rest ->
        let* found = expansion expanding ~owner ~open_path field in
        each ((field_name, found) :: expanded_newest_first) rest
    in
    each [] fields
  | Map_of (key, value) ->
    let* found = expansion expanding ~owner ~open_path value in
    Ok (Map_of (key, found))
  | Union union ->
    let rec each expanded_newest_first = function
      | [] -> Ok (Union { union with variants = List.rev expanded_newest_first })
      | (v : variant) :: rest ->
        let rec fields expanded_fields = function
          | [] -> Ok (List.rev expanded_fields)
          | (field_name, field) :: more -> (
            let* found = expansion expanding ~owner ~open_path field in
            match found with
            | Number | Whole _ | Boolean -> fields ((field_name, found) :: expanded_fields) more
            | _ -> Error (payload_not_scalar union.name v.tag field_name found))
        in
        let* payload = fields [] v.payload in
        each ({ v with payload } :: expanded_newest_first) rest
    in
    each [] union.variants
  | Number | Whole _ | Text | Boolean | Big | Set_of _ -> Ok shape

let scanned tokens =
  let count = Tokens.count tokens in
  let classes = Hashtbl.create 8 in
  let written_by_name = Hashtbl.create 8 in
  let declaration_flags = Array.make count false in
  let refused at why = Error { Type_syntax.at; why } in
  (* The aliases in written order, newest first, while the scan runs. *)
  let rec scan (at : Tokens.index) depth written_newest_first =
    if (at :> int) >= count then Ok (List.rev written_newest_first)
    else begin
      (match (kind_at tokens at, kind_at tokens (Tokens.next at)) with
       | Lexer.Name "class", Lexer.Name class_name -> Hashtbl.replace classes class_name ()
       | _ -> ());
      match alias_name_at tokens at with
      | Some name when depth = 0 ->
        let* read = Type_syntax.alias_type_at tokens (Tokens.plus at 3) ~name in
        let name_index = Tokens.next at in
        if not (is_punct tokens read.next ";") then
          refused read.next ("expected `;` to end the alias `" ^ name ^ "`: write `type " ^ name ^ " = <type>;`")
        else if is_builtin_name name then
          refused name_index ("type: `" ^ name ^ "` is a builtin type, so an alias can't be named it: name the alias otherwise")
        else if Hashtbl.mem written_by_name name then
          refused name_index ("type: a second alias `" ^ name ^ "`: an alias is declared once: rename this one, or delete it")
        else begin
          let alias = { name; shape = read.shape; name_index } in
          Hashtbl.replace written_by_name name alias;
          declaration_flags.((at :> int)) <- true;
          scan (Tokens.next read.next) depth (alias :: written_newest_first)
        end
      | _ -> scan (Tokens.next at) (depth_after (kind_at tokens at) depth) written_newest_first
    end
  in
  let* written = scan Tokens.first 0 [] in
  let expanding = { written_by_name; classes; expanded = Hashtbl.create 8 } in
  let resolved_by_name = Hashtbl.create 8 in
  let rec resolve_each = function
    | [] -> Ok { resolved_by_name; declaration_flags }
    | alias :: rest ->
      if Hashtbl.mem classes alias.name then refused alias.name_index ("type: `" ^ alias.name ^ "` names both a class and an alias: rename one")
      else (
        match expansion expanding ~owner:alias.name ~open_path:(opened alias.name { newest_first = []; names = Names.empty }) alias.shape with
        | Error why -> refused alias.name_index why
        | Ok found ->
          Hashtbl.replace resolved_by_name alias.name found;
          Hashtbl.replace expanding.expanded alias.name found;
          resolve_each rest)
  in
  resolve_each written

let is_declaration_start t (at : Tokens.index) : bool = (at :> int) < Array.length t.declaration_flags && t.declaration_flags.((at :> int))

let rec resolved t shape =
  match shape with
  | Instance name -> ( match Hashtbl.find_opt t.resolved_by_name name with Some found -> found | None -> shape)
  | Array_of inner -> Array_of (resolved t inner)
  | Record fields -> Record (Long_lists.map (fun (field_name, field) -> (field_name, resolved t field)) fields)
  | Map_of (key, value) -> Map_of (key, resolved t value)
  | Number | Whole _ | Text | Boolean | Big | Set_of _ | Union _ -> shape
