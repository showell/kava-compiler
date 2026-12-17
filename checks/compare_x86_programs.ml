(* The x86 programs' compare, its compiling half
   (scripts/x86_programs_compare.shale): every `.wasm-run` oracle under
   oracles/wasm/programs/ and oracles/wasm/extra/ (what a program prints,
   the same on every target: stdout, then stderr, then `[exit <n>]`), its
   program (the `.kava` beside it) compiled by x86/lowering's
   Program_executable. Each executable is written to the output folder and
   named in its manifest.txt with the oracle's path, for the script to run
   and hold byte for byte. A refusal is counted by its reason; kava refusing
   a program that has a run oracle, and the lowering stopping on kava's
   bug, are differences, listed, and so is a compiled program whose first
   two lines give it arguments (`// arguments`), which X1's runs don't
   pass yet. The manifest's first line is
   `total <T> refused <R> differ <D>`. Usage:
   compare_x86_programs <oracles/wasm> <out folder>. *)

(* The files under [folder] ending in [suffix], sorted, in one walk. *)
let files_under ~suffix folder =
  let rec walk folder found =
    let entries = Sys.readdir folder in
    Array.sort compare entries;
    Array.fold_left
      (fun found entry ->
        let path = Filename.concat folder entry in
        if Sys.is_directory path then walk path found else if Filename.check_suffix entry suffix then path :: found else found)
      found entries
  in
  List.rev (walk folder [])

(* Whether the program's first two lines give it arguments. *)
let has_arguments text : bool =
  match String.split_on_char '\n' text with
  | first :: second :: _ -> String.starts_with ~prefix:"// arguments" first || String.starts_with ~prefix:"// arguments" second
  | [ first ] -> String.starts_with ~prefix:"// arguments" first
  | [] -> false

let () =
  match Sys.argv with
  | [| _; oracles; output |] ->
      let runs = List.rev_append (List.rev (files_under ~suffix:".wasm-run" (Filename.concat oracles "programs"))) (files_under ~suffix:".wasm-run" (Filename.concat oracles "extra")) in
      let reasons = Hashtbl.create 16 and rows = Buffer.create 256 in
      let refused = ref 0 and differ = ref 0 and n = ref 0 in
      List.iter
        (fun oracle ->
          incr n;
          let program = Filename.chop_suffix oracle ".wasm-run" in
          let text = In_channel.with_open_bin program In_channel.input_all in
          match X86_lowering.Program_executable.compiled ~file:(Filename.basename program) text with
          | exception Failure why -> incr differ; Printf.printf "DIFFER %s: %s\n" program why
          | exception Invalid_argument why -> incr differ; Printf.printf "DIFFER %s: kava bug: %s\n" program why
          | Kava_refused why -> incr differ; Printf.printf "DIFFER %s: kava refused it: %s\n" program why
          | Lowering_refused refusal ->
              incr refused;
              Hashtbl.replace reasons refusal.what (1 + Option.value ~default:0 (Hashtbl.find_opt reasons refusal.what))
          | Compiled bytes ->
              if has_arguments text then begin
                incr differ;
                Printf.printf "DIFFER %s: compiled, but its arguments are not passed yet\n" program
              end
              else begin
                let file = Printf.sprintf "program%d" !n in
                Out_channel.with_open_gen [ Open_wronly; Open_creat; Open_trunc; Open_binary ] 0o755 (Filename.concat output file) (fun c -> output_string c bytes);
                Buffer.add_string rows (Printf.sprintf "%s\t%s\n" file oracle)
              end)
        runs;
      let counted = Hashtbl.fold (fun what count found -> (what, count) :: found) reasons [] in
      List.iter (fun (what, count) -> Printf.printf "refused %d: %s\n" count what) (List.sort compare counted);
      Out_channel.with_open_bin (Filename.concat output "manifest.txt") (fun c ->
          Printf.fprintf c "total %d refused %d differ %d\n%s" !n !refused !differ (Buffer.contents rows))
  | _ -> prerr_endline "usage: compare_x86_programs <oracles/wasm> <out folder>"; exit 2
