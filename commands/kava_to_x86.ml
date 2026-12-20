let written output bytes =
  let fresh = output ^ ".kava-to-x86-partial" in
  if Sys.file_exists fresh then Sys.remove fresh;
  Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o755 fresh (fun channel -> output_string channel bytes);
  Sys.rename fresh output

let outcome ~uninlined source =
  let file = Filename.basename source in
  let text = In_channel.with_open_bin source In_channel.input_all in
  if not uninlined then X86_lowering.Program_executable.compiled ~file text
  else
    match Middle.Kava_program.read ~file text with
    | Error (refusal : Middle.Refusal.t) -> X86_lowering.Program_executable.Kava_refused (Printf.sprintf "%s (line %d, column %d)" refusal.why refusal.position.line refusal.position.column)
    | Ok read -> X86_lowering.Program_executable.limited ~limits:X86_lowering.Inline_decisions.off ~file read

let wrote ~uninlined source output =
  match outcome ~uninlined source with
  | exception Failure why -> prerr_endline why; exit 3
  | exception Invalid_argument why -> prerr_endline ("kava bug: the x86 lowering met what its refusals let through: " ^ why); exit 3
  | Compiled { bytes; _ } -> (
      match written output bytes with
      | () -> ()
      | exception Sys_error why -> prerr_endline ("kava_to_x86: writing " ^ output ^ ": " ^ why); exit 3)
  | Kava_refused why -> prerr_endline ("refused: " ^ why); exit 1
  | Lowering_refused refusal -> prerr_endline (X86_lowering.Program_executable.refusal_text refusal); exit 1

let () =
  match Sys.argv with
  | [| _; source; output |] -> wrote ~uninlined:false source output
  | [| _; source; output; "uninlined" |] -> wrote ~uninlined:true source output
  | _ -> prerr_endline "usage: kava_to_x86 <file.kava> <out> [uninlined]"; exit 2
