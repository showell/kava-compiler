(* What each name the emitted OCaml writes stands for (docs/PLAN.md,
   "Checking the emitted OCaml"). Every value name a template writes goes
   through [emit], with its provenance; transpiler/checks/check_names.ml then reads the
   build's .cmt files and holds OCaml's own resolution of every identifier
   to it.

   While recording ([start_recording], which the transpiler's main turns on), [emit]
   writes a sentinel in place of the name, and [splice_names] gives the text with
   each sentinel replaced by its spelling, beside each name's byte offset
   and provenance: the text is byte for byte what it would be unrecorded.
   Not recording (the unit tests, by default), [emit] gives the spelling. *)

type t =
  | Roc_binder of int  (** a binding of the Roc (not a var): the node id of its Binding pattern *)
  | Roc_read of { binder : int; read : int }
      (** a read, at roc-ast node [read], the walk's Roc scoping resolves to the binding of node [binder] *)
  | Roc_var_binder of { var : int; version : int option }
      (** a binder of the var whose `var` statement has node id [var], holding the value [version] gives it (the node of its `var` statement, an assignment, a loop's body or a fold's `for`); none for a ref, which holds every version *)
  | Roc_var_read of { var : int; version : int; read : int option }
      (** a read of that var where Roc's order gives it that version; [read] is the Roc node read (a variable, or an assignment's statement), none for a read the emitter adds (a loop's call) *)
  | Module_value of string
      (** a module's top-level value, bound or read unqualified: `Parser.advance`, or a derived equality `Lexer.TokenKind.derived_is_eq` *)
  | Generated_binder of int  (** a name the emitter binds on its own (`loop_1`, `value`), numbered once per binding *)
  | Generated_read of int  (** a read of the generated binding of that number *)
  | Stdlib_value of string  (** a Stdlib value the templates call unqualified: `Stdlib.not` *)
  | Unresolved of string  (** a read the emitter can't attribute, with why: the checker fails it *)

let to_line = function
  | Roc_binder id -> Printf.sprintf "roc-binder %d" id
  | Roc_read { binder; read } -> Printf.sprintf "roc-read %d read %d" binder read
  | Roc_var_binder { var; version = Some v } -> Printf.sprintf "roc-var-binder %d version %d" var v
  | Roc_var_binder { var; version = None } -> Printf.sprintf "roc-var-binder %d every-version" var
  | Roc_var_read { var; version; read = Some read } -> Printf.sprintf "roc-var-read %d version %d read %d" var version read
  | Roc_var_read { var; version; read = None } -> Printf.sprintf "roc-var-read %d version %d" var version
  | Module_value name -> "module-value " ^ name
  | Generated_binder n -> Printf.sprintf "generated-binder %d" n
  | Generated_read n -> Printf.sprintf "generated-read %d" n
  | Stdlib_value path -> "stdlib " ^ path
  | Unresolved why -> "unresolved " ^ why

let of_line words =
  match words with
  | [ "roc-binder"; id ] -> Roc_binder (int_of_string id)
  | [ "roc-read"; binder; "read"; read ] -> Roc_read { binder = int_of_string binder; read = int_of_string read }
  | [ "roc-var-binder"; var; "version"; v ] -> Roc_var_binder { var = int_of_string var; version = Some (int_of_string v) }
  | [ "roc-var-binder"; var; "every-version" ] -> Roc_var_binder { var = int_of_string var; version = None }
  | [ "roc-var-read"; var; "version"; v; "read"; read ] ->
    Roc_var_read { var = int_of_string var; version = int_of_string v; read = Some (int_of_string read) }
  | [ "roc-var-read"; var; "version"; v ] -> Roc_var_read { var = int_of_string var; version = int_of_string v; read = None }
  | [ "module-value"; name ] -> Module_value name
  | [ "generated-binder"; n ] -> Generated_binder (int_of_string n)
  | [ "generated-read"; n ] -> Generated_read (int_of_string n)
  | [ "stdlib"; path ] -> Stdlib_value path
  | "unresolved" :: why -> Unresolved (String.concat " " why)
  | _ -> failwith ("provenance: not a provenance: " ^ String.concat " " words)

(* The names emitted while recording, by sentinel number: each with its
   spelling and provenance. *)
let recorded : (int, string * t) Hashtbl.t = Hashtbl.create 1024

let recording = ref false
let generated_count = ref 0

let start_recording () = recording := true

(* [f ()] with recording on, then off again (test/test_emitted_names.ml). *)
let record_while f =
  recording := true;
  Fun.protect ~finally:(fun () -> recording := false) f

let sentinel_start = '\001'
let sentinel_stop = '\002'

(* The one function every emitted value name goes through. *)
let emit ~provenance spelling =
  if not !recording then spelling
  else begin
    let n = Hashtbl.length recorded in
    Hashtbl.replace recorded n (spelling, provenance);
    Printf.sprintf "%c%d%c" sentinel_start n sentinel_stop
  end

(* A name the emitter binds on its own: the text of its binder and of a read
   of it, which the checker holds to each other. *)
type generated = { binder : string; read : string }

let generated spelling =
  incr generated_count;
  let n = !generated_count in
  { binder = emit ~provenance:(Generated_binder n) spelling; read = emit ~provenance:(Generated_read n) spelling }

(* A Stdlib value the templates call unqualified (`not`, `ref`, `raise`). *)
let stdlib name = emit ~provenance:(Stdlib_value ("Stdlib." ^ name)) name

(* One name of the final text: its byte offset, spelling and provenance. *)
type entry = { offset : int; spelling : string; provenance : t }

(* The text with every sentinel replaced by its spelling, and the names'
   entries in order. *)
let splice_names text =
  let out = Buffer.create (String.length text) in
  let entries = ref [] in
  let n = String.length text in
  let rec go i =
    if i < n then
      if text.[i] = sentinel_start then begin
        let stop = String.index_from text i sentinel_stop in
        let number = int_of_string (String.sub text (i + 1) (stop - i - 1)) in
        let spelling, provenance = Hashtbl.find recorded number in
        entries := { offset = Buffer.length out; spelling; provenance } :: !entries;
        Buffer.add_string out spelling;
        go (stop + 1)
      end
      else begin
        Buffer.add_char out text.[i];
        go (i + 1)
      end
  in
  go 0;
  (Buffer.contents out, List.rev !entries)

(* The side table written beside a module's .ml: one name a line,
   `<offset> <spelling> <provenance>`. *)
let table_text entries =
  String.concat "" (List.map (fun e -> Printf.sprintf "%d %s %s\n" e.offset e.spelling (to_line e.provenance)) entries)

let read_table path =
  List.map
    (fun line ->
      match String.split_on_char ' ' line with
      | offset :: spelling :: rest -> { offset = int_of_string offset; spelling; provenance = of_line rest }
      | _ -> failwith ("provenance: not a table line: " ^ line))
    (List.filter (fun l -> l <> "") (String.split_on_char '\n' (In_channel.with_open_bin path In_channel.input_all)))
