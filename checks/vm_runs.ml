let text path =
  if Filename.check_suffix path ".kava" then
    match Middle.Kava_reader.read ~file:(Filename.basename path) (Corpus.read_source path) with
    | Ok reader -> Middle.Ownership.vm_text reader
    | Error (refusal : Middle.Refusal.t) -> failwith (Printf.sprintf "%s: the reader refuses it: %s" path refusal.why)
  else Oracle_compare.text path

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

type console = { out : string; counts : string; every_counts : string }

let console src : (console, string) result =
  let run arguments out = Vm_commands.js_vm_main ~out (src :: arguments) in
  match captured (run []) with
  | Error raised -> Error ("the run broke: " ^ raised)
  | Ok (plain, plain_code) -> (
    let counted label arguments =
      match captured (run arguments) with
      | Error raised -> Error (Printf.sprintf "%s, the run broke: %s" label raised)
      | Ok (printed, code) -> (
        if code <> plain_code then Error (Printf.sprintf "%s, exit %d where without it %d" label code plain_code)
        else match counts_apart ~plain printed code with Error why -> Error (label ^ ": " ^ why) | Ok line -> Ok (line ^ "\n"))
    in
    match (counted "--counts" [ "--counts" ], counted "--collect-at-every-allocation --counts" [ "--collect-at-every-allocation"; "--counts" ]) with
    | Ok counts, Ok every_counts -> Ok { out = Printf.sprintf "%s[exit %d]\n" plain plain_code; counts; every_counts }
    | Error why, _ | _, Error why -> Error why)

let canvas goldens ~path src : (string, string) result =
  match captured (fun out -> Vm_commands.js_canvas_main ~out (Oracle_compare.canvas_arguments goldens ~path src)) with
  | Ok (printed, code) -> Ok (Printf.sprintf "%s[exit %d]\n" printed code)
  | Error raised -> Error ("the run broke: " ^ raised)
