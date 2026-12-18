let read path = In_channel.with_open_bin path In_channel.input_all

let inputs ~suffix folder = Oracle_compare.inputs ~suffix folder

let port_places library text = Oracle_texts.places_text (Oracle_texts.places_outcome library text)

let () =
  match Sys.argv with
  | [| _; folder |] ->
    let corpus = Long_lists.map (fun path -> (path, path ^ ".places", Ast.Core)) (inputs ~suffix:".places" folder) in
    let canvas = Long_lists.map (fun path -> (path, path ^ ".canvas-places", Ast.Canvas)) (inputs ~suffix:".canvas-places" folder) in
    let all = Long_lists.append corpus canvas in
    let differing =
      List.filter_map
        (fun (path, oracle_path, library) ->
          let oracle = read oracle_path in
          match port_places library (Oracle_compare.text path) with
          | got when got = oracle -> None
          | got -> (
            match Oracle_compare.first_difference oracle got with
            | Some (line, expected, actual) -> Some (Printf.sprintf "%s, line %d:\n    oracle: %s\n    port:   %s" oracle_path line expected actual)
            | None -> Some (oracle_path ^ ", differs, but no line does (a line break)"))
          | exception e -> Some (Printf.sprintf "%s, the run broke: %s" path (Printexc.to_string e)))
        all
    in
    Printf.printf "vm places: %d of %d match\n" (List.length all - List.length differing) (List.length all);
    List.iteri (fun i detail -> if i < 10 then Printf.printf "  %s\n" detail) differing;
    if differing <> [] || all = [] then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/vm/programs>\n" Sys.argv.(0);
    exit 2
