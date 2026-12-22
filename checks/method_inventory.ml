open Middle
open Lowering_facts

type form = Called | Read | Item

type site = { receiver : string; form : form; name : string; program : string; at : Lexer.source_position }

let receiver_word facts (receiver : Ast.expression) : string =
  match receiver with
  | Name (owner, (Global _ | Undeclared), _) -> owner
  | _ -> (
      match Node_kinds.natural facts receiver with
      | Some Value_kind.Text -> "string"
      | Some (Value_kind.Array _) -> "array"
      | Some (Value_kind.Object _) -> "record"
      | Some (Value_kind.Map _) -> "Map"
      | Some (Value_kind.Set _) -> "Set"
      | Some Value_kind.Integer -> "integer"
      | Some Value_kind.Number -> "number"
      | Some Value_kind.Boolean -> "boolean"
      | None -> "no kind")

let program_sites ~program (facts : Program_facts.t) (tree : Ast.program) : site list =
  let found = ref [] and callees = Hashtbl.create 16 in
  let add receiver form name at = found := { receiver; form; name; program; at } :: !found in
  Tree_nodes.iter
    (fun node ->
      match (node : Tree_nodes.node) with
      | An_expression (Call { callee = Member { receiver; key; position; _ }; _ }) ->
          Hashtbl.replace callees position.offset ();
          add (receiver_word facts receiver) Called key position
      | An_expression (Call { callee = Name (name, (Global _ | Undeclared), position); _ }) -> add "global" Called name position
      | An_expression (Member { receiver; key; position; _ }) when not (Hashtbl.mem callees position.offset) ->
          let receiver = receiver_word facts receiver in
          add receiver Read (if receiver = "record" then "<field>" else key) position
      | An_expression (Index { receiver; position; _ }) -> add (receiver_word facts receiver) Item "" position
      | _ -> ())
    tree.statements;
  !found

let spelled form name = match form with Called -> name ^ "()" | Read -> "." ^ name | Item -> "[]"

let owner_word (owner : Builtin_table.row_owner) : string =
  match owner with
  | Method_of String -> "string"
  | Method_of Array -> "array"
  | Method_of owner -> Builtin_table.owner_name owner
  | Global _ | Canvas_host -> "global"

let is_in_table receiver name : bool = List.exists (fun (owner, listed) -> owner_word owner = receiver && listed = name) Builtin_table.called_rows

let table_word form receiver name : string =
  match form with Called -> if is_in_table receiver name then "in the table" else "not in the table" | Read | Item -> "-"

let counted n noun = Printf.sprintf "%d %s%s" n noun (if n = 1 then "" else "s")

let inventory (sites : site list) : string =
  let groups = Hashtbl.create 64 in
  List.iter (fun s -> let k = (s.receiver, s.form, s.name) in Hashtbl.replace groups k (s :: Option.value ~default:[] (Hashtbl.find_opt groups k))) sites;
  let used =
    Hashtbl.fold
      (fun (receiver, form, name) group lines ->
        let ordered = List.sort (fun a b -> compare (a.program, a.at.line, a.at.column) (b.program, b.at.line, b.at.column)) group in
        let first = List.hd ordered in
        let programs = List.sort_uniq compare (Long_lists.map (fun s -> s.program) ordered) in
        ( (receiver, spelled form name),
          Printf.sprintf "%s\t%s\t%s in %s\tfirst %s:%d:%d\t%s" receiver (spelled form name) (counted (List.length ordered) "site") (counted (List.length programs) "program") first.program first.at.line
            first.at.column (table_word form receiver name) )
        :: lines)
      groups []
  in
  let unused =
    List.filter_map
      (fun (owner, name) ->
        let receiver = owner_word owner in
        if Hashtbl.mem groups (receiver, Called, name) then None
        else Some ((receiver, spelled Called name), Printf.sprintf "%s\t%s\tno site\t-\tin the table" receiver (spelled Called name)))
      Builtin_table.called_rows
  in
  String.concat "" (Long_lists.map (fun (_, line) -> line ^ "\n") (List.sort compare (Long_lists.append used unused)))

let () =
  match Sys.argv with
  | [| _; oracles; output |] ->
      let runs = Corpus.files_under ~suffix:".wasm-run" (Filename.concat oracles "programs") in
      let sites =
        List.concat_map
          (fun oracle ->
            let path = Filename.chop_suffix oracle ".wasm-run" in
            let file = Filename.basename path in
            match Kava_program.read ~file (Corpus.read_source path) with
            | Error (refusal : Refusal.t) -> failwith (path ^ ": kava refused it: " ^ refusal.why)
            | Ok read ->
                let lifted = Comparators.lifted read in
                let facts = Program_facts.of_read ~exports:[] ~keep:[] lifted in
                program_sites ~program:(Corpus.key path) facts lifted.compilers_tree)
          runs
      in
      let text = inventory sites in
      Out_channel.with_open_bin (Filename.concat output "method_inventory.txt") (fun c -> output_string c text)
  | _ -> prerr_endline "usage: method_inventory <oracles/wasm> <out folder>"; exit 2
