let read path = In_channel.with_open_bin path In_channel.input_all

let inputs ~suffix folder = Oracle_compare.inputs ~suffix folder

let captured run =
  let buffer = Buffer.create 4096 in
  match run (Buffer.add_string buffer) with
  | code -> Ok (Buffer.contents buffer, code)
  | exception e -> Error (Printexc.to_string e)

let is_number w : bool = w <> "" && String.for_all (fun c -> c >= '0' && c <= '9') w

let is_counts_line l : bool =
  match String.split_on_char ' ' l with
  | [ "js-vm:"; "steps"; a; "cells"; b; "live"; c; "collections"; d ] -> is_number a && is_number b && is_number c && is_number d
  | _ -> false

let is_start_up_line l : bool =
  match String.split_on_char ' ' l with
  | [ "js-vm"; "start-up:"; "cells"; a; "live"; b ] -> is_number a && is_number b
  | _ -> false

let counts_apart ~plain printed code =
  let all = String.split_on_char '\n' printed in
  let found = List.filteri (fun _ l -> is_counts_line l || is_start_up_line l) all in
  match found with
  | [] -> if printed = plain then Ok "none" else Error "printed other than without --counts, and no counts line"
  | [ start_up; line ] when is_start_up_line start_up && is_counts_line line ->
    let count = List.length all - 1 in
    let at = fst (List.fold_left (fun (found, i) l -> ((if l = line then i else found), i + 1)) (-1, 0) all) in
    let rest = String.concat "\n" (List.filteri (fun i _ -> i <> at && i <> at - 1) all) in
    let wanted = if code = 0 then count - 1 else count - 2 in
    if at <> wanted || at < 1 || List.nth all (at - 1) <> start_up then
      Error (Printf.sprintf "its counts line is line %d of %d, not where js-vm prints it (exit %d), after its start-up line" (at + 1) count code)
    else if rest <> plain then Error "printed other than without --counts, its counts lines aside"
    else Ok (start_up ^ "\n" ^ line)
  | _ -> Error "not one start-up line then one counts line"

let verdict path oracle_path got =
  let oracle = read oracle_path in
  if got = oracle then None
  else
    match Oracle_compare.first_difference oracle got with
    | Some (line, expected, actual) ->
      Some (Printf.sprintf "%s, line %d:\n    oracle: %s\n    port:   %s" oracle_path line expected actual)
    | None -> Some (path ^ ", differs, but no line does (a line break)")

let () =
  match Sys.argv with
  | [| _; folder; goldens_path |] ->
    let goldens = Oracle_compare.parsed_goldens (read goldens_path) in
    let differing = ref [] in
    let note = function None -> 0 | Some detail -> differing := detail :: !differing; 1 in
    let console = inputs ~suffix:".out" folder in
    let out_differ = ref 0 and counts_differ = ref 0 and every_differ = ref 0 in
    List.iter
      (fun path ->
        let src = Oracle_compare.text path in
        let run arguments out = Vm_commands.js_vm_main ~out (src :: arguments) in
        match captured (run []) with
        | Error raised ->
          out_differ := !out_differ + note (Some (path ^ ", the run broke: " ^ raised));
          incr counts_differ;
          incr every_differ
        | Ok (plain, plain_code) ->
          out_differ := !out_differ + note (verdict path (path ^ ".out") (Printf.sprintf "%s[exit %d]\n" plain plain_code));
          let counted label arguments oracle_suffix =
            match captured (run arguments) with
            | Error raised -> note (Some (Printf.sprintf "%s, %s, the run broke: %s" path label raised))
            | Ok (printed, code) -> (
              if code <> plain_code then note (Some (Printf.sprintf "%s, %s, exit %d where without it %d" path label code plain_code))
              else
                match counts_apart ~plain printed code with
                | Error why -> note (Some (Printf.sprintf "%s, %s: %s" path label why))
                | Ok line -> note (verdict path (path ^ oracle_suffix) (line ^ "\n")))
          in
          counts_differ := !counts_differ + counted "--counts" [ "--counts" ] ".counts";
          every_differ := !every_differ + counted "--collect-at-every-allocation --counts" [ "--collect-at-every-allocation"; "--counts" ] ".every.counts")
      console;
    let canvas = inputs ~suffix:".log" folder in
    let logs_differ =
      List.fold_left
        (fun differ path ->
          match captured (fun out -> Vm_commands.js_canvas_main ~out (Oracle_compare.canvas_arguments goldens ~path (Oracle_compare.text path))) with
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
