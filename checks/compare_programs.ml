let read path = In_channel.with_open_bin path In_channel.input_all
let write path text = Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc text)

let one_line text = String.concat " " (String.split_on_char '\n' (String.trim text))

let places_found text part =
  let n = String.length part in
  let rec walk i found =
    if i + n > String.length text then List.rev found
    else if String.sub text i n = part then walk (i + 1) (i :: found)
    else walk (i + 1) found
  in
  walk 0 []

type listed = {
  source : string;
  tier : string;
  kind : [ `Console | `Canvas ];
  refused_at : string option;
  is_load_only : bool;
  expected : string;
  arguments : string option;
}

let listed_programs text =
  let fields line =
    let n = String.length line in
    let rec skip_spaces i = if i < n && line.[i] = ' ' then skip_spaces (i + 1) else i in
    let rec field_end i = if i < n && line.[i] <> ' ' then field_end (i + 1) else i in
    let rec take count i taken =
      if count = 0 then List.rev (String.trim (String.sub line i (n - i)) :: taken)
      else
        let start = skip_spaces i in
        let stop = field_end start in
        if start = stop then List.rev taken else take (count - 1) stop (String.sub line start (stop - start) :: taken)
    in
    take 5 0 []
  in
  let parsed line =
    match fields line with
    | [ source; tier; kind; verdict; expected; rest ] ->
      if tier <> "fast" && tier <> "slow" then failwith ("PROGRAMS: no tier `" ^ tier ^ "`: " ^ line);
      let kind = match kind with "console" -> `Console | "canvas" -> `Canvas | other -> failwith ("PROGRAMS: no kind `" ^ other ^ "`: " ^ line) in
      let is_load_only : bool = verdict = "accepted:load-only" in
      let refused_at =
        if verdict = "accepted" || is_load_only then None
        else if String.starts_with ~prefix:"refused:" verdict then Some (String.sub verdict 8 (String.length verdict - 8))
        else failwith ("PROGRAMS: no verdict `" ^ verdict ^ "`: " ^ line)
      in
      let arguments = if rest = "" then None else Some rest in
      { source; tier; kind; refused_at; is_load_only; expected; arguments }
    | _ -> failwith ("PROGRAMS: `" ^ line ^ "` is not `<source> <tier> <kind> <verdict> <expected> [<arguments>]`")
  in
  String.split_on_char '\n' text
  |> List.filter (fun l -> String.trim l <> "" && not (String.starts_with ~prefix:"#" (String.trim l)))
  |> Long_lists.map parsed

let composed_text ~inputs manifest =
  let piece line =
    let path, literal =
      match places_found line " until " with
      | at :: _ -> (String.sub line 0 at, Some (String.sub line (at + 7) (String.length line - at - 7)))
      | [] -> (line, None)
    in
    let text = read (Filename.concat inputs path) in
    let text =
      match literal with
      | None -> text
      | Some literal -> (
        match places_found text ("\n" ^ literal) with
        | [ at ] -> String.sub text 0 (at + 1)
        | found -> failwith (Printf.sprintf "%s: %s has %d lines starting `%s`, not one" manifest path (List.length found) literal))
    in
    if text <> "" && not (String.ends_with ~suffix:"\n" text) then text ^ "\n" else text
  in
  let lines = List.filter (fun l -> l <> "" && not (String.starts_with ~prefix:"#" l)) (Long_lists.map String.trim (String.split_on_char '\n' (read manifest))) in
  if lines = [] then failwith (manifest ^ " names no file");
  String.concat "" (Long_lists.map piece lines)

let with_arguments ~name arguments text =
  let inner =
    let t = String.trim arguments in
    let n = String.length t in
    if n < 2 || t.[0] <> '[' || t.[n - 1] <> ']' then failwith ("arguments `" ^ arguments ^ "` are no JSON array")
    else String.trim (String.sub t 1 (n - 2))
  in
  if String.exists (fun c -> c = '"' || c = '\\' || Char.code c >= 128) name then
    failwith ("the program's name `" ^ name ^ "` holds a quote, a backslash or a non-ASCII byte, which the array's text would have to escape");
  let literal = "([\"node\", \"" ^ name ^ "\"" ^ (if inner = "" then "" else ", " ^ inner) ^ "])" in
  let key = "process.argv" in
  let is_name_char c : bool = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true | _ -> false in
  let is_whole at : bool =
    let after = at + String.length key in
    (after >= String.length text || not (is_name_char text.[after])) && (at = 0 || not (is_name_char text.[at - 1] || text.[at - 1] = '.'))
  in
  let found = List.filter is_whole (places_found text key) in
  if found = [] then failwith "the program has arguments but reads no `process.argv`";
  let out = Buffer.create (String.length text + 64) in
  let last =
    List.fold_left
      (fun from at ->
        Buffer.add_string out (String.sub text from (at - from));
        Buffer.add_string out literal;
        at + String.length key)
      0 found
  in
  Buffer.add_string out (String.sub text last (String.length text - last));
  Buffer.contents out

let canvas_oracle_path source ~expected =
  let tested = "test_programs/" in
  if Filename.check_suffix source ".program" then (
    let named = Filename.basename source ^ ".log" in
    if Filename.basename expected <> named then failwith (Printf.sprintf "a canvas composition's expected file is named %s, for %s, not %s" named source (Filename.basename expected));
    Filename.chop_suffix expected ".log")
  else if String.starts_with ~prefix:tested source then
    "oracles/vm/programs/" ^ String.sub source (String.length tested) (String.length source - String.length tested)
  else failwith ("a canvas program's source is under test_programs/, or is a `.program`, not " ^ source)

let printed_with_exit run =
  let buffer = Buffer.create 4096 in
  let code = run (Buffer.add_string buffer) in
  Buffer.add_string buffer (Printf.sprintf "[exit %d]\n" code);
  Buffer.contents buffer

let difference ~what expected got =
  match Oracle_compare.first_difference expected got with
  | Some (line, e, g) -> Printf.sprintf "%s: line %d: expected `%s`, got `%s`" what line e g
  | None -> what ^ ": the bytes differ, no line does"

let middle_ms = ref 0

let outcome ~inputs ~goldens ~out_folder ~index ~node ~canvas_node (p : listed) =
  middle_ms := 0;
  let name = Filename.basename p.source in
  let text = if Filename.check_suffix p.source ".program" then composed_text ~inputs p.source else read p.source in
  let started = Sys.time () in
  let read_program = Middle.Kava_program.typed ~file:name text in
  middle_ms := int_of_float ((Sys.time () -. started) *. 1000.);
  match (read_program, p.refused_at) with
  | Error (r : Middle.Refusal.t), Some step ->
    let line = Printf.sprintf "kava: %s (line %d, column %d)\n" r.why r.position.line r.position.column in
    let said = Middle.Refusal.step_word r.rule in
    if said <> step then Printf.sprintf "fail refused at %s, not %s: %s" said step (one_line r.why)
    else if line <> read p.expected then "fail " ^ difference ~what:"refusal" (read p.expected) line
    else "refused " ^ step
  | Error r, None -> Printf.sprintf "fail refused at %s: %s" (Middle.Refusal.step_word r.rule) (one_line r.why)
  | Ok _, Some step -> "fail accepted, where it is refused at " ^ step
  | Ok typed, None ->
    let strip = Middle.Kava_output.strip typed in
    let vm_text = match p.arguments with None -> strip | Some arguments -> with_arguments ~name arguments strip in
    (match p.kind with
     | `Console ->
       let js = Filename.concat out_folder (Printf.sprintf "%02d.js" index) in
       write js strip;
       node js
     | `Canvas -> ());
    let canvas_arguments () =
      let path = canvas_oracle_path p.source ~expected:p.expected in
      if p.expected <> path ^ ".log" then failwith ("a canvas program's expected file is " ^ path ^ ".log, not " ^ p.expected);
      Oracle_compare.canvas_arguments goldens ~path vm_text
    in
    let canvas_log () = printed_with_exit (fun out -> Vm_commands.js_canvas_main ~out (canvas_arguments ())) in
    (if p.kind = `Canvas && Filename.check_suffix p.source ".program" then
       match canvas_arguments () with
       | frames :: _ :: rest ->
         let js = Filename.concat out_folder (Printf.sprintf "%02d.canvas.js" index) in
         write js vm_text;
         canvas_node js frames (rest <> [])
       | _ -> failwith "Oracle_compare.canvas_arguments gives the frames and the text first");
    if not (Sys.file_exists p.expected) then (
      match p.kind with
      | `Console -> "fail no expected file " ^ p.expected
      | `Canvas ->
        let kept = Filename.concat out_folder (Printf.sprintf "%02d.canvas" index) in
        write (kept ^ ".js") vm_text;
        write (kept ^ ".log") (canvas_log ());

        Printf.sprintf "fail no expected file %s; the VM's log is %s.log, of the strip text %s.js" p.expected kept kept)
    else
      let got =
        match p.kind with
        | `Console -> printed_with_exit (fun out -> Vm_commands.js_vm_main ~out [ vm_text ])
        | `Canvas -> canvas_log ()
      in
      let expected = read p.expected in
      let is_bare : bool = expected = "[exit 0]\n" in
      if is_bare && not p.is_load_only then "fail the expected file is `[exit 0]` alone, but the program isn't marked load-only"
      else if p.is_load_only && not is_bare then "fail the program is marked load-only, but its expected file isn't `[exit 0]` alone"
      else if got = expected then "match" else "fail " ^ difference ~what:"vm" expected got

let () =
  match Sys.argv with
  | [| _; list_path; tier; inputs; goldens_path; out_folder |] ->
    let listed = try listed_programs (read list_path) with Failure why -> prerr_endline why; exit 2 in
    let listed = List.filter (fun (p : listed) -> p.tier = tier) listed in
    let goldens = Oracle_compare.parsed_goldens (read goldens_path) in
    List.iteri
      (fun index (p : listed) ->
        let started = Sys.time () in
        let node js = Printf.printf "node\t%s\t%s\t%s\t%s\n" p.source js p.expected (Option.value p.arguments ~default:"") in
        let canvas_node js frames has_keys =
          Printf.printf "canvas-node\t%s\t%s\t%s\t%s\t%s\n" p.source js p.expected frames (if has_keys then "keys" else "")
        in
        let said = try outcome ~inputs ~goldens ~out_folder ~index ~node ~canvas_node p with e -> "fail raised " ^ one_line (Printexc.to_string e) in
        let kind = match p.kind with `Console -> "console" | `Canvas -> "canvas" in
        let verdict = match p.refused_at with None -> "accepted" | Some step -> "refused:" ^ step in
        Printf.printf "program\t%s\t%s\t%s\t%s\t%d\t%d\n%!" p.source kind verdict said (int_of_float ((Sys.time () -. started) *. 1000.)) !middle_ms)
      listed
  | _ ->
    prerr_endline "usage: compare_programs.exe <PROGRAMS> <fast|slow> <composition inputs> <goldens.txt> <out folder>";
    exit 2
