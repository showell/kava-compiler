(* kava_to_x86: a kava program to a static x86-64 executable (the x86
   design's driver). Usage: kava_to_x86 <file.kava> <out>. Writes the
   executable into a fresh file beside <out> (mode 755) and renames it over
   <out>, so an existing <out> gets the new mode too, and exits 0; or prints
   kava's refusal or the lowering's "not compiled yet" to stderr and exits
   1; a usage error exits 2; on kava's bug (a Failure, every text of which
   starts with `kava bug:` or `x86 bug:`, or an Invalid_argument) or a
   write that fails (a Sys_error) prints it and exits 3. *)

(* [bytes] to [output]: a fresh file beside it, made 755, renamed over it. *)
let written output bytes =
  let fresh = output ^ ".kava-to-x86-partial" in
  if Sys.file_exists fresh then Sys.remove fresh;
  Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_excl; Open_binary ] 0o755 fresh (fun channel -> output_string channel bytes);
  Sys.rename fresh output

let () =
  match Sys.argv with
  | [| _; source; output |] -> (
      let text = In_channel.with_open_bin source In_channel.input_all in
      match X86_lowering.Program_executable.compiled ~file:(Filename.basename source) text with
      | exception Failure why -> prerr_endline why; exit 3
      | exception Invalid_argument why -> prerr_endline ("kava bug: the x86 lowering met what its refusals let through: " ^ why); exit 3
      | Compiled { bytes; _ } -> (
          match written output bytes with
          | () -> ()
          | exception Sys_error why -> prerr_endline ("kava_to_x86: writing " ^ output ^ ": " ^ why); exit 3)
      | Kava_refused why -> prerr_endline ("refused: " ^ why); exit 1
      | Lowering_refused refusal -> prerr_endline (X86_lowering.Program_executable.refusal_text refusal); exit 1)
  | _ -> prerr_endline "usage: kava_to_x86 <file.kava> <out>"; exit 2
