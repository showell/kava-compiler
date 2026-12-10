(* roc-ast's flat tree (`roc-ast --flat`, format 1, in roc-ast's
   FORMAT.md), read as it is: numbered nodes, each with its kind, its span
   (none for a node such as `args`), its attributes and its children, in
   the printer's order. The reader (reader.ml) gives it Roc's shapes. *)

type node = {
  id : int;  (** the node's number in its file, from 1, as roc-ast counts *)
  kind : string;  (** Roc's name for it: `s-decl`, `e-lambda`, `p-ident` *)
  span : Span.t option;
  attributes : (string * string) list;  (** in the order they came *)
  children : node list;
}

type file = { path : string; root : node }

type t = { roc_version : string; files : file list }

let attribute node name = List.assoc_opt name node.attributes

(* A node while its file is read: its children are known only later. *)
type growing = {
  growing_kind : string;
  growing_span : Span.t option;
  mutable attributes_reversed : (string * string) list;
  mutable children_reversed : int list;
}

let file_of path rows =
  let table : (int, growing) Hashtbl.t = Hashtbl.create 4096 in
  let count = ref 0 in
  let find id =
    match Hashtbl.find_opt table id with
    | Some node -> node
    | None -> Tool_output.malformed "%s: node %d is named before its line" path id
  in
  List.iter
    (fun fields ->
      match fields with
      | [ "n"; parent; kind; line; column; end_line; end_column ] ->
        incr count;
        let id = !count in
        let parent = Tool_output.int_field "parent" parent in
        Hashtbl.replace table id
          {
            growing_kind = Tool_output.unescape kind;
            growing_span = Tool_output.span_fields ~line ~column ~end_line ~end_column;
            attributes_reversed = [];
            children_reversed = [];
          };
        if parent = 0 then (if id <> 1 then Tool_output.malformed "%s: node %d has no parent" path id)
        else
          let holder = find parent in
          holder.children_reversed <- id :: holder.children_reversed
      | [ "a"; node; name; value ] ->
        let holder = find (Tool_output.int_field "node" node) in
        holder.attributes_reversed <-
          (Tool_output.unescape name, Tool_output.unescape value) :: holder.attributes_reversed
      | _ -> Tool_output.malformed "%s: not a node or attribute line: %s" path (String.concat "\t" fields))
    rows;
  let rec build id =
    let growing = find id in
    {
      id;
      kind = growing.growing_kind;
      span = growing.growing_span;
      attributes = List.rev growing.attributes_reversed;
      children = List.rev_map build growing.children_reversed;
    }
  in
  if !count = 0 then Tool_output.malformed "%s: no nodes" path;
  { path; root = build 1 }

let read path =
  match Tool_output.read_lines path with
  | [] -> Tool_output.malformed "%s is empty" path
  | header :: rest ->
    let roc_version = Tool_output.header_version ~expected_words:[ "roc-ast"; "flat"; "1" ] header in
    (* Each `== <path>` line starts a file; its rows run to the next. *)
    let rec files current rows lines =
      let finished () =
        match current with None -> [] | Some path -> [ file_of path (List.rev rows) ]
      in
      match lines with
      | [] -> finished ()
      | line :: more when String.length line >= 3 && String.sub line 0 3 = "== " ->
        finished () @ files (Some (String.sub line 3 (String.length line - 3))) [] more
      | line :: more ->
        if current = None then Tool_output.malformed "%s: a row before any `==` line" path;
        files current (String.split_on_char '\t' line :: rows) more
    in
    { roc_version; files = files None [] rest }
