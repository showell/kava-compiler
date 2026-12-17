(* kava_to_x86: a kava program to a static x86-64 executable (the x86
   design's driver). Usage: kava_to_x86 <file.kava> <out>. Writes the
   executable (mode 755) and exits 0; or prints kava's refusal or the
   lowering's "not compiled yet" to stderr and exits 1; on kava's bug (a
   Failure, every text of which starts with `kava bug:` or `x86 bug:`, or
   an Invalid_argument) prints it and exits 3. *)

let () =
  match Sys.argv with
  | [| _; source; output |] -> (
      let text = In_channel.with_open_bin source In_channel.input_all in
      match X86_lowering.Program_executable.compiled ~file:(Filename.basename source) text with
      | exception Failure why -> prerr_endline why; exit 3
      | exception Invalid_argument why -> prerr_endline ("kava bug: the x86 lowering met what its refusals let through: " ^ why); exit 3
      | Compiled bytes ->
          Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o755 output (fun channel -> output_string channel bytes)
      | Kava_refused why -> prerr_endline ("refused: " ^ why); exit 1
      | Lowering_refused refusal -> prerr_endline (X86_lowering.Program_executable.refusal_text refusal); exit 1)
  | _ -> prerr_endline "usage: kava_to_x86 <file.kava> <out>"; exit 2
