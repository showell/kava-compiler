let rec kava_files found folder =
  let names = Sys.readdir folder in
  Array.sort compare names;
  Array.fold_left
    (fun found name ->
      let path = Filename.concat folder name in
      if Sys.is_directory path then kava_files found path
      else if Filename.check_suffix name ".kava" then path :: found
      else found)
    found names

let cause text =
  let first = match String.index_opt text '\n' with Some i -> String.sub text 0 i | None -> text in
  let out = Buffer.create (String.length first) in
  String.iteri
    (fun i c ->
      let is_digit c : bool = c >= '0' && c <= '9' in
      if not (is_digit c) then Buffer.add_char out c else if i = 0 || not (is_digit first.[i - 1]) then Buffer.add_char out 'N')
    first;
  Buffer.contents out

let () =
  match Array.to_list Sys.argv with
  | _ :: (_ :: _ as folders) ->
      let files = List.concat_map (fun folder -> List.rev (kava_files [] folder)) folders in
      let compiled = ref 0 and refused = ref 0 and kava_refused = ref 0 in
      let crashes = ref [] in
      List.iter
        (fun source ->
          let text = In_channel.with_open_bin source In_channel.input_all in
          let crash why = crashes := (source, why) :: !crashes in
          match Wasm_lowering.Program_module.compiled ~file:(Filename.basename source) ~exports:[] ~keep:[] ~free_body:Wasm_backend.Strings_runtime.Listing text with
          | exception Failure why -> crash why
          | exception Invalid_argument why -> crash ("kava bug: the lowering met what its refusals let through: " ^ why)
          | exception e -> crash ("uncaught exception: " ^ Printexc.to_string e)
          | Compiled _ -> incr compiled
          | Lowering_refused _ -> incr refused
          | Kava_refused _ -> incr kava_refused)
        files;
      let accepted = List.length files - !kava_refused in
      let crashes = List.rev !crashes in
      List.iter (fun (source, why) -> Printf.printf "CRASH %s: %s\n" source why) crashes;
      let groups = Hashtbl.create 8 in
      List.iter (fun (_, why) -> let c = cause why in Hashtbl.replace groups c (1 + Option.value ~default:0 (Hashtbl.find_opt groups c))) crashes;
      List.iter (fun (c, n) -> Printf.printf "CAUSE %d: %s\n" n c) (List.sort compare (List.of_seq (Hashtbl.to_seq groups)));
      Printf.printf "swept %d programs: %d compiled, %d refused not compiled yet, %d kava refused\n" (List.length files) !compiled !refused !kava_refused;
      if crashes = [] then Printf.printf "NO CRASHES: %d of %d programs kava accepts compile or are refused by name\n" accepted accepted
      else begin
        Printf.printf "CRASHES: %d of %d programs kava accepts crash the wasm compiler\n" (List.length crashes) accepted;
        exit 1
      end
  | _ -> prerr_endline "usage: wasm_no_crashes <oracles folder>"; exit 2
