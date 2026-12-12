(* Hand-written, not generated. The VM's end-to-end compare (docs/VM.md,
   lane 5): the transpiled VM, run by the hand drivers' bodies
   (driver/vm_commands.ml), against every oracle the refresh wrote under
   oracles/vm/programs, byte for byte:

   - each console input (a file with an `.out` beside it), run as js-vm
     with --counts on the doubling schedule: what it printed but the
     counts line, then `[exit <code>]`, against `.out`; the counts line
     (`none` when the program was refused before it ran) against `.counts`;
   - the same input run collecting at every allocation: its counts line
     against `.every.counts`, and what it printed but that line must be
     `.out` too (a root the collector misses shows there), as the refresh
     requires of js-vm;
   - each canvas input (a `.log` beside it), recorded as js-canvas: the
     playground's samples at goldens.txt's frames, keys and clicks, and
     js/tests/canvas_rails at 3 frames, as the refresh ran them, against
     `.log`.

     compare_vm.exe <oracles/vm/programs> <oracles/vm/goldens.txt>

   It prints one line a kind, `vm out: N of M match`, `vm counts: ...`,
   `vm every counts: ...`, `vm logs: ...`, then each differing input with
   its first differing line (ten at most), and exits 1 when any differs or
   a kind compared none. A run that raises (a crash in the port, or a Roc
   crash the drivers repeat) differs too. *)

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

(* What a run printed, and its exit code, or the exception it raised. *)
let captured run =
  let buffer = Buffer.create 4096 in
  match run (Buffer.add_string buffer) with
  | code -> Ok (Buffer.contents buffer, code)
  | exception e -> Error (Printexc.to_string e)

let counts_prefix = "js-vm: steps "

(* [printed] without its counts line, and the line (`none` when there is
   none), as the refresh splits them. *)
let counts_apart printed =
  let lines = String.split_on_char '\n' printed in
  match List.partition (fun l -> String.starts_with ~prefix:counts_prefix l) lines with
  | [ line ], rest -> (String.concat "\n" rest, line)
  | _, _ -> (printed, "none")

(* One comparison's verdict: None when equal, or the detail to print. *)
let verdict path oracle_path got =
  let oracle = read oracle_path in
  if got = oracle then None
  else
    match Oracle_compare.first_difference oracle got with
    | Some (line, expected, actual) ->
      Some (Printf.sprintf "%s, line %d:\n    oracle: %s\n    port:   %s" oracle_path line expected actual)
    | None -> Some (path ^ ", differs, but no line does (a line break)")

(* goldens.txt's lines: each sample's name, frames, keys and clicks
   (`-` for no keys), as the refresh reads them. *)
let parsed_goldens text =
  String.split_on_char '\n' text
  |> List.filter (fun l -> String.trim l <> "")
  |> List.map (fun l ->
         match List.filter (( <> ) "") (String.split_on_char ' ' l) with
         | name :: frames :: rest ->
           let keys = match rest with k :: _ when k <> "-" -> k | _ -> "" in
           let clicks = match rest with _ :: c :: _ -> c | _ -> "" in
           (name, (frames, keys, clicks))
         | _ -> failwith ("goldens.txt: `" ^ l ^ "` is not `<name> <frames> [<keys>|-] [<clicks>]`"))

(* js-canvas's run for a canvas input, its arguments as the refresh gave
   them: a sample's from goldens.txt, a rail's 3 frames alone. *)
let canvas_run goldens path out =
  let name = Filename.remove_extension (Filename.basename path) in
  let frames_text, keys_text, clicks_text =
    if Filename.basename (Filename.dirname path) = "canvas_rails" then ("3", "", "")
    else
      match List.assoc_opt name goldens with
      | Some golden -> golden
      | None -> failwith (path ^ " is named in no line of goldens.txt")
  in
  match (Vm_commands.whole_number frames_text, Vm_commands.parsed_clicks clicks_text) with
  | Some frames, Some clicks ->
    Vm_commands.js_canvas ~out ~frames ~keys:(String.split_on_char ',' keys_text) ~clicks (read path)
  | _ -> failwith (path ^ ": goldens.txt's frames or clicks don't parse")

let () =
  match Sys.argv with
  | [| _; folder; goldens_path |] ->
    let goldens = parsed_goldens (read goldens_path) in
    let differing = ref [] in
    let note = function None -> 0 | Some detail -> differing := detail :: !differing; 1 in
    let console = inputs ~suffix:".out" folder in
    let out_differ = ref 0 and counts_differ = ref 0 and every_differ = ref 0 in
    List.iter
      (fun path ->
        let src = read path in
        let run collecting out = Vm_commands.js_vm ~out src { collecting; counts_line = Vm_commands.Printed } in
        (match captured (run Vm.Doubling) with
         | Ok (printed, code) ->
           let text, line = counts_apart printed in
           out_differ := !out_differ + note (verdict path (path ^ ".out") (Printf.sprintf "%s[exit %d]\n" text code));
           counts_differ := !counts_differ + note (verdict path (path ^ ".counts") (line ^ "\n"))
         | Error raised ->
           out_differ := !out_differ + note (Some (path ^ ", the run broke: " ^ raised));
           incr counts_differ);
        match captured (run Vm.Every_allocation) with
        | Ok (printed, code) ->
          let text, line = counts_apart printed in
          let same_out = verdict path (path ^ ".out") (Printf.sprintf "%s[exit %d]\n" text code) in
          let same_out = Option.map (fun d -> "collecting at every allocation, " ^ d) same_out in
          let counted = verdict path (path ^ ".every.counts") (line ^ "\n") in
          every_differ := !every_differ + min 1 (note same_out + note counted)
        | Error raised -> every_differ := !every_differ + note (Some (path ^ ", collecting at every allocation, the run broke: " ^ raised)))
      console;
    let canvas = inputs ~suffix:".log" folder in
    let logs_differ =
      List.fold_left
        (fun differ path ->
          match captured (canvas_run goldens path) with
          | Ok (printed, code) -> differ + note (verdict path (path ^ ".log") (Printf.sprintf "%s[exit %d]\n" printed code))
          | Error raised -> differ + note (Some (path ^ ", the run broke: " ^ raised)))
        0 canvas
    in
    let total_console = List.length console and total_canvas = List.length canvas in
    Printf.printf "vm out: %d of %d match\n" (total_console - !out_differ) total_console;
    Printf.printf "vm counts: %d of %d match\n" (total_console - !counts_differ) total_console;
    Printf.printf "vm every counts: %d of %d match\n" (total_console - !every_differ) total_console;
    Printf.printf "vm logs: %d of %d match\n" (total_canvas - logs_differ) total_canvas;
    List.iteri (fun i detail -> if i < 10 then Printf.printf "  %s\n" detail) (List.rev !differing);
    if !differing <> [] || total_console = 0 || total_canvas = 0 then exit 1
  | _ ->
    Printf.eprintf "usage: %s <oracles/vm/programs> <oracles/vm/goldens.txt>\n" Sys.argv.(0);
    exit 2
