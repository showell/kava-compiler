(* Roc's own scoping, as its canonicalizer (Can) resolved it: roc-types'
   format 2 binding records (roc-types' FORMAT.md, "Bindings"), and the one
   rule that holds a walk's answer to them (docs/PLAN.md, "Roc's own
   scoping as the Roc side"). Two checks use it: the walk's in main.exe
   (Translate.definition) and the emitted OCaml's in transpiler/checks/check_names.ml.

   An `l` record is a local read: its span, and the tag and span of the
   pattern Can binds it to. An `r` record is a var reassignment: the
   reassigned name's span (FORMAT.md says the statement's; roc-types
   0.1.0_RC1's format 2 writes the `$name` alone, `54.4-54.10` for
   `$after = $after + 1` at 54.4-54.23) and the var's pattern span. Joined
   to roc-ast's tree by span, a reassignment by where it starts, which both
   spans share. Desugaring makes lookups of its own (string interpolation binds a
   pattern at a part's own span and reads it there), so a binding at the
   read's own span is dropped; after that, a read must have exactly one
   binding span, or the answer says how it doesn't. *)

type binding = { tag : string; span : Span.t }

type module_bindings = {
  path : string;
  reads : (Span.t, binding) Hashtbl.t;  (** the `l` records, by the read's span (several a span) *)
  reassignments : (Span.position, Span.t) Hashtbl.t;  (** the `r` records: where the statement starts, the var pattern's span *)
}

(* What a roc-types output holds: format 2's records, or why there are none. *)
type t = Held of module_bindings list | Absent of string

(* The line every check prints when it has no records to hold anything to:
   never skipped silently. *)
let skipped_line why = "can check: skipped: no format-2 file (" ^ why ^ ")"

let span_of ~what l c el ec =
  match Tool_output.span_fields ~line:l ~column:c ~end_line:el ~end_column:ec with
  | Some s -> s
  | None -> Tool_output.malformed "a binding record's %s has no span" what

let of_lines ~source lines =
  match lines with
  | [] -> Tool_output.malformed "%s is empty" source
  | header :: rest -> (
    match String.split_on_char ' ' header with
    | [ "roc-types"; "1"; _ ] -> Absent (source ^ " is roc-types format 1, which has no binding records")
    | _ ->
      ignore (Tool_output.header_version ~expected_words:[ "roc-types"; "2" ] header);
      let modules = ref [] in
      let current = ref None in
      List.iter
        (fun line ->
          if String.length line >= 3 && String.sub line 0 3 = "== " then begin
            let m = { path = String.sub line 3 (String.length line - 3); reads = Hashtbl.create 1024; reassignments = Hashtbl.create 64 } in
            modules := m :: !modules;
            current := Some m
          end
          else
            let holder () =
              match !current with Some m -> m | None -> Tool_output.malformed "%s: a row before any `==` line" source
            in
            match String.split_on_char '\t' line with
            | [ "l"; l; c; el; ec; tag; bl; bc; bel; bec ] ->
              Hashtbl.add (holder ()).reads (span_of ~what:"read" l c el ec) { tag; span = span_of ~what:"binding" bl bc bel bec }
            | [ "r"; l; c; el; ec; bl; bc; bel; bec ] ->
              Hashtbl.add (holder ()).reassignments (span_of ~what:"reassignment" l c el ec).start (span_of ~what:"var" bl bc bel bec)
            | ("l" | "r") :: _ -> Tool_output.malformed "%s: not a binding record: %s" source line
            | _ -> ())
        rest;
      Held (List.rev !modules))

let read path = of_lines ~source:path (Tool_output.read_lines path)

(* The module at [path]; roc-types can list a module more than once (once
   for each module that reaches it), and the first is taken. A module the
   app never reaches has no records, which the run must not take for
   "no local reads": it stops. *)
let for_module modules path =
  match List.find_opt (fun m -> String.equal m.path path) modules with
  | Some m -> m
  | None -> Tool_output.malformed "roc-types gave no binding records for %s" path

(* Can's binding for the read (or, with [assignment], the reassignment) at
   [span]. *)
type answer = Can_binding of Span.t | Can_none | Can_several of Span.t list

let binding_for m ~assignment (span : Span.t) =
  let candidates =
    if assignment then Hashtbl.find_all m.reassignments span.start
    else List.map (fun b -> b.span) (Hashtbl.find_all m.reads span)
  in
  match List.sort_uniq compare (List.filter (fun s -> s <> span) candidates) with
  | [] -> Can_none
  | [ s ] -> Can_binding s
  | several -> Can_several several

(* A walk's answer for one read, as roc-ast's nodes give it. *)
type walk_binding =
  | Walk_pattern of Span.t option  (** a binding pattern (`p-ident`): Can's span is its own *)
  | Walk_var of { statement : Span.t option; name : string }
      (** a `var $x` statement: Can's span is the name's, `$` and all, inside the statement's first line *)
  | Walk_module_value of string  (** the module's own top-level value of this name *)

type walk_answer = { read_span : Span.t option; read_name : string; assignment : bool; walk : walk_binding }

let walk_text = function
  | Walk_pattern (Some s) -> "the pattern at " ^ Span.to_string s
  | Walk_pattern None -> "a pattern with no span"
  | Walk_var { statement = Some s; name } -> Printf.sprintf "`var %s` at %s" name (Span.to_string s)
  | Walk_var { statement = None; name } -> Printf.sprintf "`var %s`, with no span" name
  | Walk_module_value name -> "the module's top-level " ^ name

(* Whether Can's binding span [can] is the walk's binding. [top_level] is
   each top-level definition's name (its last part, for `Type.f`) and span. *)
let walk_matches ~top_level walk (can : Span.t) =
  match walk with
  | Walk_pattern (Some s) -> s = can
  | Walk_var { statement = Some s; name } ->
    can.start.line = s.start.line && can.stop.line = s.start.line && can.start.column > s.start.column
    && can.stop.column - can.start.column = String.length name
  | Walk_module_value name -> List.exists (fun (n, (s : Span.t)) -> n = name && s.start = can.start) top_level
  | Walk_pattern None | Walk_var { statement = None; _ } -> false

let read_text a =
  Printf.sprintf "the %s `%s`%s" (if a.assignment then "assignment to" else "read") a.read_name
    (match a.read_span with Some s -> " at " ^ Span.to_string s | None -> "")

(* Each answer that differs from Can's, as a sentence naming both. A module
   value the walk names, which Can has no local lookup for, agrees only if
   the module has no top-level value of that name (an import's, say). A read
   with no span (roc-ast gives a punned record field, `{ under }`, none) can't
   be joined and is passed over here; transpiler/checks/check_names.ml counts them in
   its `can check:` line. *)
let disagreements m ~top_level answers =
  List.filter_map
    (fun a ->
      match a.read_span with
      | None -> None
      | Some span -> (
        match (binding_for m ~assignment:a.assignment span, a.walk) with
        | Can_binding can, walk when walk_matches ~top_level walk can -> None
        | Can_binding can, walk ->
          Some (Printf.sprintf "%s: the walk binds it to %s, Roc's Can to the pattern at %s" (read_text a) (walk_text walk) (Span.to_string can))
        | Can_none, Walk_module_value name when not (List.mem_assoc name top_level) -> None
        | Can_none, walk -> Some (Printf.sprintf "%s: the walk binds it to %s, Roc's Can has no local binding for it" (read_text a) (walk_text walk))
        | Can_several spans, walk ->
          Some
            (Printf.sprintf "%s: the walk binds it to %s, Roc's Can to several patterns: %s" (read_text a) (walk_text walk)
               (String.concat ", " (List.map Span.to_string spans)))))
    answers

(* One module's records, with its top-level definitions (each name's last
   part and the definition's span), for [disagreements]. *)
type held_module = { bindings : module_bindings; top_level : (string * Span.t) list }
