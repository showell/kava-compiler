(* Roc names to OCaml names. Roc's values are snake case already; its type
   names are capitalized words (TokenPlace), which become snake case
   (token_place). A Roc name that is an OCaml keyword gets a trailing
   underscore (`end` -> `end_`). A tag becomes a constructor in OCaml's
   style (TemplateWhole -> Template_whole). port/names.txt, reviewed by hand, renames
   any name first: one `RocName ocaml_name` a line, `#` for a comment. *)

(* [modules]: port/module_names.txt's lines (read_module_names), each a
   Roc module whose OCaml module is another than its own name. *)
type t = { renames : (string, string) Hashtbl.t; modules : (string * string) list }

(* A table of renames alone, every module under its own name. *)
let of_renames renames = { renames; modules = [] }

let keywords =
  [ "and"; "as"; "assert"; "begin"; "class"; "constraint"; "do"; "done"; "downto"; "else"; "end";
    "exception"; "external"; "false"; "for"; "fun"; "function"; "functor"; "if"; "in"; "include";
    "inherit"; "initializer"; "lazy"; "let"; "match"; "method"; "module"; "mutable"; "new"; "nonrec";
    "object"; "of"; "open"; "or"; "private"; "rec"; "sig"; "struct"; "then"; "to"; "true"; "try";
    "type"; "val"; "virtual"; "when"; "while"; "with"; "effect"; "land"; "lor"; "lxor"; "lsl"; "lsr"; "asr"; "mod" ]

let is_keyword name = List.mem name keywords

(* The stems of the names generated code binds, each followed by `_N`
   (translate.ml's `generated_name`: `loop_1`, `evaluated_2`). *)
let generated_stems = [ "loop"; "evaluated"; "tuple_item"; "tried" ]

(* Whether [name] is spelled as a generated name: a stem, `_`, digits. *)
let is_generated_spelling name =
  List.exists
    (fun stem ->
      let prefix = stem ^ "_" in
      let n = String.length prefix in
      String.length name > n
      && String.sub name 0 n = prefix
      && String.for_all (function '0' .. '9' -> true | _ -> false) (String.sub name n (String.length name - n)))
    generated_stems

(* Whether [name] may be a names.txt target, which the emitted text spells
   as it is: an OCaml identifier (a letter or `_`, then letters, digits and
   `_`; `_` alone binds nothing), no keyword, no prime, which generated
   names alone take (`loop_1'`, translate.ml's `generated_name`), and not
   spelled as a generated name (`loop_1`). *)
let is_rename_target name =
  let first_ok = function 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false in
  let rest_ok = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false in
  name <> "" && name <> "_" && first_ok name.[0]
  && String.for_all rest_ok name
  && (not (is_keyword name))
  && not (is_generated_spelling name)

let read path =
  let renames = Hashtbl.create 16 in
  List.iteri
    (fun index line ->
      let line = String.trim line in
      if line <> "" && line.[0] <> '#' then
        match String.split_on_char ' ' line |> List.filter (fun w -> w <> "") with
        | [ roc; ocaml ] when is_rename_target ocaml -> Hashtbl.replace renames roc ocaml
        | [ _; ocaml ] ->
          Tool_output.malformed "%s:%d: %S renames to %S, which a names.txt target can't be (a keyword, a prime, a generated name's spelling, or not an identifier)" path (index + 1) line ocaml
        | _ -> Tool_output.malformed "%s:%d: not `RocName ocaml_name`: %S" path (index + 1) line)
    (Tool_output.read_lines path);
  { renames; modules = [] }

(* Constructors the emitted text writes: a Roc tag spelled so would be
   read as OCaml's (`Some`/`None` stand for a local Result, translate.ml's
   is_optional_result). *)
let reserved_constructors = [ "Ok"; "Err"; "Error"; "Early_return"; "Some"; "None" ]

let is_renamed t roc_name = Hashtbl.mem t.renames roc_name

(* A builtin's error tag, keyed in names.txt by the builtin: the line
   `List.find_first.NotFound No_match` names find_first's NotFound. *)
let builtin_error t ~builtin roc_tag = Hashtbl.find_opt t.renames (builtin ^ "." ^ roc_tag)

(* TokenPlace -> token_place; Lexer.TokenPlace -> token_place. *)
let snake_case name =
  let base = match String.rindex_opt name '.' with Some at -> String.sub name (at + 1) (String.length name - at - 1) | None -> name in
  let out = Buffer.create (String.length base + 4) in
  String.iteri
    (fun i c ->
      if c >= 'A' && c <= 'Z' then begin
        if i > 0 then Buffer.add_char out '_';
        Buffer.add_char out (Char.lowercase_ascii c)
      end
      else Buffer.add_char out c)
    base;
  Buffer.contents out

(* A Roc module's OCaml module by the plain rule: TokenLines -> Token_lines. *)
let plain_module roc_module = String.capitalize_ascii (snake_case roc_module)

(* port/module_names.txt: one `RocModule Ocaml_module` a line, `#` for a
   comment: a Roc module the run writes, or reads, as another OCaml module
   than its own name (the Roc-shaped tree beside the hand Ast). Each name
   is a capitalized identifier; a Roc module has one line, and an OCaml
   module one Roc module (main.ml also refuses a Roc module's own name as a
   target: module_names_taken), so two Roc modules never meet in one. *)
let read_module_names path =
  let is_module_name m =
    m <> ""
    && (match m.[0] with 'A' .. 'Z' -> true | _ -> false)
    && String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) m
  in
  let pairs =
    List.concat
      (List.mapi
         (fun index line ->
           let line = String.trim line in
           if line = "" || line.[0] = '#' then []
           else
             match String.split_on_char ' ' line |> List.filter (fun w -> w <> "") with
             | [ roc; ocaml ] when is_module_name roc && is_module_name ocaml -> [ (roc, ocaml) ]
             | _ -> Tool_output.malformed "%s:%d: not `RocModule Ocaml_module`: %S" path (index + 1) line)
         (Tool_output.read_lines path))
  in
  List.iter
    (fun (roc, ocaml) ->
      if List.length (List.filter (fun (r, _) -> r = roc) pairs) > 1 then Tool_output.malformed "%s: %s is named twice" path roc;
      if List.length (List.filter (fun (_, o) -> o = ocaml) pairs) > 1 then Tool_output.malformed "%s: two modules are written as %s" path ocaml)
    pairs;
  pairs

(* The lines of [t]'s module table whose OCaml module is the own name of a
   Roc module of [source_modules] (main.ml refuses them). *)
let module_names_taken t ~source_modules =
  List.filter (fun (_, ocaml) -> List.exists (fun m -> plain_module m = ocaml) source_modules) t.modules

(* A Roc module's OCaml module: port/module_names.txt's, else the plain rule. *)
let ocaml_module t roc_module = match List.assoc_opt roc_module t.modules with Some m -> m | None -> plain_module roc_module

(* The .ml file a Roc module is written to: roc_shaped_ast.ml for Ast. *)
let ocaml_file t roc_module = String.uncapitalize_ascii (ocaml_module t roc_module) ^ ".ml"

(* A value's OCaml name, and whether it was renamed for a keyword (which
   earns a suspicion marker where it is declared). *)
(* Roc's `!` (an effectful function's name, `Vm.run!`) is no OCaml
   identifier byte. A value's `!` is spelled `_effect` (`run_effect`):
   dropping it would capture, since Roc's `key! = host.key!` sits beside a
   `key` in Vm.roc. A type named for such a function drops it
   (`spread_called!_argument` is spread_called_argument). *)
let without_bangs name = String.concat "" (String.split_on_char '!' name)
let bangs_spelled name = String.concat "_effect" (String.split_on_char '!' name)

let value t roc_name =
  match Hashtbl.find_opt t.renames roc_name with
  | Some ocaml -> (ocaml, false)
  | None ->
    let roc_name = bangs_spelled roc_name in
    if is_keyword roc_name then (roc_name ^ "_", true) else (roc_name, false)

let type_name t roc_name =
  match Hashtbl.find_opt t.renames roc_name with
  | Some ocaml -> ocaml
  | None ->
    let snake = without_bangs (snake_case roc_name) in
    if is_keyword snake then snake ^ "_" else snake
(* A Roc tag to an OCaml constructor: split at each capital after the
   first, lowercase the rest, join with `_` (TemplateWhole ->
   Template_whole). A names.txt line overrides. *)
let constructor t roc_tag =
  match Hashtbl.find_opt t.renames roc_tag with
  | Some ocaml -> ocaml
  | None ->
    let snake = snake_case roc_tag in
    String.capitalize_ascii snake
