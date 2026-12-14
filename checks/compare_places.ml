(* Hand-written, not generated. The places compare (docs/VM.md): every
   console input under oracles/vm/programs with a `.places` beside it
   compiled by the port on the core library, and every canvas input with a
   `.canvas-places` on the canvas library, its places printed by the hand
   printer (checks/bytecode_places.ml), then the refresh's `[exit 0]` line,
   against that oracle (oracles/roc/BytecodePlaces.roc's) byte for byte. The
   refresh writes one for each input that compiles, so a refusal here
   differs. A run that raises differs too.

     compare_places.exe <oracles/vm/programs>

   It prints `vm places: N of M match`, then each differing input with its
   first differing line (ten at most), and exits 1 when any differs or none
   was compared. *)

let read path = In_channel.with_open_bin path In_channel.input_all

(* Every file under [folder] with a `<suffix>` oracle beside it, sorted. *)
let rec inputs ~suffix folder =
  Sys.readdir folder |> Array.to_list |> List.sort compare
  |> List.concat_map (fun name ->
         let path = Filename.concat folder name in
         if Sys.is_directory path then inputs ~suffix path
         else if Filename.check_suffix name suffix then []
         else if Sys.file_exists (path ^ suffix) then [ path ]
         else [])

(* What the oracle holds of a run: the places and `[exit 0]`, or the refusal
   and `[exit 1]`. *)
let port_places library text =
  match Bytecode_places.program_places text library with
  | Ok printed -> printed ^ "[exit 0]\n"
  | Error refusal -> refusal ^ "[exit 1]\n"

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
          match port_places library (read path) with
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
