(* The memory facts' escapes and liveness (lowering_facts/escapes.ml,
   liveness.ml; W8's L2): a plant for each escape rule beside its near
   miss, kava's ownership facts read, the refusals that come before the
   analysis, the page contract's check, and the two analyses' growth held
   by words. Its line: `WASM ESCAPES: N of N cases`. *)

open Wasm_lowering
open Lowering_facts

let failures = ref 0
let checks = ref 0

let check what (ok : bool) =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let check_text what got expected =
  incr checks;
  if got <> expected then begin
    incr failures;
    Printf.printf "FAIL %s\n  got      %s\n  expected %s\n" what got expected
  end

exception Stopped of string

let analysed ?(exports = []) ?(keep = []) text =
  match Program_module.analysed ~file:"plant.kava" ~exports ~keep text with
  | Ok r -> r
  | Error why -> raise (Stopped ("a plant stopped: " ^ why ^ "\n" ^ text))

(* A plant's check, a stopped plant its failure. *)
let guarded what f =
  match f () with
  | () -> ()
  | exception Stopped why -> incr checks; incr failures; Printf.printf "FAIL %s: %s\n" what why
  | exception Invalid_argument why -> incr checks; incr failures; Printf.printf "FAIL %s: Invalid_argument %s\n" what why

let outcome_text (o : Escapes.outcome) =
  match o with
  | Local -> "local"
  | Passed_down -> "passed down"
  | Escapes reasons -> String.concat ", " (List.map Escapes.reason_text reasons)

(* The outcomes of [owner]'s sites of [form], in written order. *)
let outcomes ?exports text ~owner form =
  let _, _, e = analysed ?exports text in
  String.concat "; "
    (List.filter_map (fun (s : Escapes.site) -> if s.owner = owner && s.form = form then Some (outcome_text s.outcome) else None) (Escapes.sites e))

let plant what text ~owner form expected = guarded what (fun () -> check_text what (outcomes text ~owner form) expected)

(* ---- Value_records. ---- *)

(* A dump's lines with each reason's place (` (line:column)`) cut. *)
let without_places text =
  let b = Buffer.create (String.length text) in
  let n = String.length text in
  let i = ref 0 in
  while !i < n do
    let is_place =
      text.[!i] = ' ' && !i + 1 < n && text.[!i + 1] = '('
      &&
      match String.index_from_opt text (!i + 1) ')' with
      | Some close -> String.for_all (fun c -> (c >= '0' && c <= '9') || c = ':') (String.sub text (!i + 2) (close - !i - 2))
      | None -> false
    in
    if is_place then i := String.index_from text (!i + 1) ')' + 1
    else begin
      Buffer.add_char b text.[!i];
      incr i
    end
  done;
  Buffer.contents b

let values_dump text =
  let read, facts, _ = analysed text in
  without_places (String.trim (Value_records.dump (Value_records.of_program read facts)))

let values what text expected = guarded what (fun () -> check_text what (values_dump text) expected)

(* The rule read before Lower_refusals: a use the lowering refuses for an
   object (console.log) still makes the set a reference. *)
let values_unrefused what text expected =
  guarded what (fun () ->
      match Middle.Kava_program.read ~file:"plant.kava" text with
      | Error (refusal : Middle.Refusal.t) -> raise (Stopped ("kava refused: " ^ refusal.why))
      | Ok read ->
          let read = Comparators.lifted read in
          let facts = Program_facts.of_read ~exports:[] ~keep:[] read in
          check_text what (without_places (String.trim (Value_records.dump (Value_records.of_program read facts)))) expected)

let read_text path = In_channel.with_open_bin path In_channel.input_all

let kept text name number =
  let _, _, e = analysed text in
  Escapes.kept e name number

(* The live bindings after [owner]'s first site of [form], by binding. *)
let live_names ?(nth = 0) text ~owner form =
  let read, facts, e = analysed text in
  let l = Liveness.of_program read facts e in
  let found = ref None in
  let seen = ref 0 in
  let rec walk_expression (x : Ast.expression) =
    (match Escapes.site_at e x with
     | Some s when s.owner = owner && s.form = form ->
         if !seen = nth then found := Liveness.live_after l x;
         incr seen
     | _ -> ());
    match x with
    | Binary { left; right; _ } -> walk_expression left; walk_expression right
    | Assign { value; _ } -> walk_expression value
    | Call { arguments; callee; _ } ->
        walk_expression callee;
        List.iter (function Ast.Single a | Spread (a, _) -> walk_expression a) arguments
    | Member { receiver; _ } -> walk_expression receiver
    | Array_lit (items, _) -> List.iter (function Ast.Single a | Spread (a, _) -> walk_expression a) items
    | _ -> ()
  and walk_statement (s : Ast.statement) =
    match s with
    | Expression x -> walk_expression x
    | Declare (_, ds) -> List.iter (fun (d : Ast.declarator) -> Option.iter walk_expression d.init) ds
    | Return x -> walk_expression x
    | If (t, a, b) -> walk_expression t; walk_statement a; walk_statement b
    | While { body; _ } | For_of { body; _ } -> walk_statement body
    | For { init; body; update; _ } -> walk_statement init; Option.iter walk_expression update; walk_statement body
    | Block_statement { statements; _ } -> List.iter walk_statement statements
    | Function_declaration { definition; _ } -> List.iter walk_statement definition.statements
    | _ -> ()
  in
  List.iter walk_statement read.compilers_tree.statements;
  match !found with
  | None -> "no site"
  | Some holders ->
      (* Each binding's name, through its declaration's place and text. *)
      let names =
        List.map
          (fun (h : Escapes.holder) ->
            match h with
            | Iterated _ -> "(for-of)"
            | Named b ->
            match Program_facts.Binding_table.find_opt facts.declarations b with
            | Some (p : Lexer.source_position) ->
                let rest = String.sub text p.offset (String.length text - p.offset) in
                let stop = ref 0 in
                while !stop < String.length rest && (match rest.[!stop] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) do incr stop done;
                String.sub rest 0 !stop
            | None -> "?")
          holders
      in
      String.concat " " (List.sort compare names)

(* The names of the holders that may reach [owner]'s [nth] site of [form]
   (Escapes.holders), sorted. *)
let holder_names ?(nth = 0) text ~owner form =
  let read, facts, e = analysed text in
  let seen = ref 0 and found = ref None in
  let rec walk_expression (x : Ast.expression) =
    (match Escapes.site_at e x with
     | Some s when s.owner = owner && s.form = form -> if !seen = nth then found := Some (Escapes.holders e x); incr seen
     | _ -> ());
    match x with
    | Binary { left; right; _ } -> walk_expression left; walk_expression right
    | Assign { value; _ } -> walk_expression value
    | Call { arguments; callee; _ } -> walk_expression callee; List.iter (function Ast.Single a | Spread (a, _) -> walk_expression a) arguments
    | Member { receiver; _ } -> walk_expression receiver
    | Array_lit (items, _) -> List.iter (function Ast.Single a | Spread (a, _) -> walk_expression a) items
    | Object_lit (parts, _) -> List.iter (function Ast.Field { value; _ } | Object_spread (value, _) -> walk_expression value) parts
    | _ -> ()
  and walk_statement (s : Ast.statement) =
    match s with
    | Expression x -> walk_expression x
    | Declare (_, ds) -> List.iter (fun (d : Ast.declarator) -> Option.iter walk_expression d.init) ds
    | Return x -> walk_expression x
    | If (c, a, b) -> walk_expression c; walk_statement a; walk_statement b
    | While { body; _ } | For_of { body; _ } -> walk_statement body
    | For { init; body; update; _ } -> walk_statement init; Option.iter walk_expression update; walk_statement body
    | Block_statement { statements; _ } -> List.iter walk_statement statements
    | Function_declaration { definition; _ } -> List.iter walk_statement definition.statements
    | _ -> ()
  in
  List.iter walk_statement read.compilers_tree.statements;
  match !found with
  | None -> "no site"
  | Some holders ->
      let name (h : Escapes.holder) =
        match h with
        | Iterated _ -> "(for-of)"
        | Named b -> (
            match Program_facts.Binding_table.find_opt facts.declarations b with
            | Some (p : Lexer.source_position) ->
                let stop = ref p.offset in
                while !stop < String.length text && (match text.[!stop] with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) do incr stop done;
                String.sub text p.offset (!stop - p.offset)
            | None -> "?")
      in
      String.concat " " (List.sort_uniq compare (List.map name holders))

(* Liveness.freeable_after's answer for [owner]'s [nth] site of [form],
   asked of each expression and declaration statement in turn. *)
let freeable ?(nth = 0) text ~owner form =
  let read, facts, e = analysed text in
  let l = Liveness.of_program read facts e in
  let answers = ref [] in
  let rec walk (s : Ast.statement) =
    List.iter
      (fun (x, ok) -> match Escapes.site_at e x with Some site when site.owner = owner && site.form = form -> answers := ok :: !answers | _ -> ())
      (Liveness.freeable_after l s);
    match s with
    | If (_, a, b) -> walk a; walk b
    | While { body; _ } | For_of { body; _ } -> walk body
    | For { init; body; _ } -> walk init; walk body
    | Block_statement { statements; _ } -> List.iter walk statements
    | Switch { cases; _ } -> List.iter (fun (c : Ast.case) -> List.iter walk c.statements) cases
    | Function_declaration { definition; _ } -> List.iter walk definition.statements
    | _ -> ()
  in
  List.iter walk read.compilers_tree.statements;
  match List.nth_opt (List.rev !answers) nth with Some true -> "freeable" | Some false -> "kept" | None -> "no site"

let refusal_of text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> refusal.what

(* The whole text a refused page prints (Lower_refusals.text), its lead-in
   up to the first colon. *)
let page_lead_in text ~exports =
  match Program_module.compiled ~file:"plant.kava" ~exports ~keep:[] ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> List.hd (String.split_on_char ':' (Lower_refusals.text refusal))

let lowered_page ?(keep = []) text ~exports =
  match Program_module.compiled ~file:"plant.kava" ~exports ~keep ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> refusal.what

(* A page's item stores whose append traps (page_checked's answer), each
   by its owner, the line its store is on. *)
let trapped_appends ?(keep = []) text ~exports =
  let read, facts, _ = analysed ~exports ~keep text in
  match Lower_exports.page_checked read facts with
  | Ok stores -> String.concat " " (List.map (fun (e : Ast.expression) -> match e with Assign { position; _ } -> Printf.sprintf "line %d" position.line | _ -> "?") stores)
  | Error r -> r.what

let page ?(keep = []) text ~exports =
  let read, facts, _ = analysed ~exports ~keep text in
  match Lower_exports.page_checked read facts with Ok _ -> "kept" | Error r -> r.what

(* ---- Pass_reset: which loops' passes hand their heap back. ---- *)

(* Each loop of [owner]'s, in written order: "proved" or "kept". *)
let passes text ~owner =
  let read, facts, e = analysed text in
  let p = Pass_reset.proved_loops read facts e (Scalar_sites.of_program read facts e) in
  let found = ref [] in
  let rec walk (s : Ast.statement) =
    match s with
    | While { body; _ } -> found := s :: !found; walk body
    | For { body; _ } -> found := s :: !found; walk body
    | For_of { body; _ } -> found := s :: !found; walk body
    | If (_, a, b) -> walk a; walk b
    | Block_statement { statements; _ } -> List.iter walk statements
    | Switch { cases; _ } -> List.iter (fun (c : Ast.case) -> List.iter walk c.statements) cases
    | _ -> ()
  in
  let statements =
    if owner = "_start" then read.compilers_tree.statements
    else
      match List.find_opt (fun (f : Program_facts.top_function) -> f.definition.name = owner) facts.function_order with
      | Some f -> f.definition.statements
      | None -> []
  in
  List.iter walk statements;
  String.concat " " (List.rev_map (fun s -> if Pass_reset.is_proved p s then "proved" else "kept") !found)

let reset what text ~owner expected = guarded what (fun () -> check_text what (passes text ~owner) expected)

(* A site Liveness.freeable_after lets its statement free (it would get an
   O2 free or an append), and whether it is inside a proved loop (so it gets
   neither): the statement `w = w + "b"` in [owner]. *)
let freeable_in_proved text =
  let read, facts, e = analysed text in
  let p = Pass_reset.proved_loops read facts e (Scalar_sites.of_program read facts e) in
  let l = Liveness.of_program read facts e in
  let found = ref [] in
  let rec walk (s : Ast.statement) =
    match s with
    | Expression (Assign { value = Binary _ as site; _ }) ->
        List.iter (fun (x, ok) -> if x == site then found := (ok, Option.fold ~none:false ~some:(Pass_reset.is_in_proved_loop p) (Escapes.site_index e x)) :: !found)
          (Liveness.freeable_after l s)
    | While { body; _ } | For { body; _ } | For_of { body; _ } -> walk body
    | If (_, a, b) -> walk a; walk b
    | Block_statement { statements; _ } -> List.iter walk statements
    | _ -> ()
  in
  List.iter (fun (f : Program_facts.top_function) -> List.iter walk f.definition.statements) facts.function_order;
  !found

(* ---- Scalar_sites: which object literals are scalar replaced. ---- *)

(* The replaced literals, one `owner {keys}` a line (Scalar_sites.dump). *)
let replaced text =
  let read, facts, e = analysed text in
  String.trim (Scalar_sites.dump (Scalar_sites.of_program read facts e))

let scalar what text expected = guarded what (fun () -> check_text what (replaced text) expected)

(* ---- Growth: the analyses' words at 1x and 8x. ---- *)
let words text =
  let read, facts, _ = analysed text in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let e = Escapes.of_program read facts ~answers:(Value_records.escapes_answers (Value_records.of_program read facts)) in
  ignore (Liveness.of_program read facts e);
  ignore (Pass_reset.proved_loops read facts e (Scalar_sites.of_program read facts e));
  (Gc.allocated_bytes () -. before) /. float_of_int (Sys.word_size / 8)

(* Growth: words, here; the analyses' and Lower_refusals' instructions,
   whose hazards include scans that allocate nothing, are held by
   scripts/compiler_growth.shale (test/growth_counted.ml's `escapes:` and
   `refusals:` probes), counted, so load on the box cannot move them. *)
let grows name make n =
  let small = words (make n) and large = words (make (8 * n)) in
  let ratio = large /. small in
  check (Printf.sprintf "%s grows linearly (words at 8x / at 1x: %.2f; linear 8, quadratic 64, bound 14)" name ratio) (ratio < 14.0)

(* The lowering's words after kava's read (Program_facts, its refusals and
   the module), at 1x and 8x: a record's layout read once per fields list
   (Record_layout) and its kind compared by identity (Value_kind.equal),
   where each use of a wide record had cost its width, or its width
   squared. *)
let lowering_words text =
  let read, _, _ = analysed text in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  ignore (Program_module.module_of_read ~file:"plant.kava" ~exports:[] ~keep:[] ~free_body:Listing read);
  (Gc.allocated_bytes () -. before) /. float_of_int (Sys.word_size / 8)

(* Words from n to 8n, at an n past the runtime block's fixed words. *)
let lowering_grows name make ~n =
  let ratio = lowering_words (make (8 * n)) /. lowering_words (make n) in
  check (Printf.sprintf "%s is lowered in linear words (at 8x / at 1x: %.2f; linear 8, quadratic 64, bound 14)" name ratio) (ratio < 14.0)

open Growth_shapes

let () =
  (* Local, and its near miss, returned. *)
  plant "an array used only here is local" "function f(): number { const a: number[] = [1, 2]; return a[0]; }\nconsole.log(f());" ~owner:"f" Array_literal "local";
  plant "near miss: returned" "function f(): number[] { const a: number[] = [1, 2]; return a; }\nconsole.log(f().length);" ~owner:"f" Array_literal "returned";
  plant "String(n)'s text used only here is local" "function f(n: number): i64 { const t: string = String(n); return t.length; }\nconsole.log(f(1));" ~owner:"f" Stringified "local";
  plant "near miss: String(n)'s text returned" "function f(n: number): string { const t: string = String(n); return t; }\nconsole.log(f(1));" ~owner:"f" Stringified "returned";
  plant "a string method's new text used only here is local" "function f(s: string): i64 { const t: string = s.trim(); return t.length; }\nconsole.log(f(\" a \"));" ~owner:"f" Remade "local";
  plant "near miss: a string method's new text returned" "function f(s: string): string { const t: string = s.toUpperCase(); return t; }\nconsole.log(f(\"a\"));" ~owner:"f" Remade "returned";
  plant "a split's array used only here is local" "function f(s: string): i64 { const t: string[] = s.split(\",\"); return t.length; }\nconsole.log(f(\"a,b\"));" ~owner:"f" Split "local";
  plant "an array's slice used only here is local" "function f(xs: number[]): i64 { const t: number[] = xs.slice(0, 1); return t.length; }\nconsole.log(f([1, 2]));" ~owner:"f" Array_sliced "local";
  plant "near miss: an array's slice returned" "function f(xs: number[]): number[] { const t: number[] = xs.slice(0, 1); return t; }\nconsole.log(f([1, 2]).length);" ~owner:"f" Array_sliced "returned";
  plant "a spread literal used only here is local" "function f(xs: number[]): i64 { const t: number[] = [...xs, 1]; return t.length; }\nconsole.log(f([1, 2]));" ~owner:"f" Array_literal "local";
  plant "near miss: a spread literal returned" "function f(xs: number[]): number[] { return [...xs, 1]; }\nconsole.log(f([1, 2]).length);" ~owner:"f" Array_literal "returned";
  plant "near miss: a split's array returned" "function f(s: string): string[] { const t: string[] = s.split(\",\"); return t; }\nconsole.log(f(\"a,b\").length);" ~owner:"f" Split "returned";
  (* A value read back out of a field is the value stored there. *)
  plant "`o.k = s; return o.k` returns s"
    "type B = { s: string };\nfunction f(t: string): string { const o: B = { s: \"\" }; const s: string = t + \"!\"; o.s = s; return o.s; }\nconsole.log(f(\"a\"));"
    ~owner:"f" Text_joined "returned";
  plant "near miss: stored and never read back out, it is local"
    "type B = { s: string };\nfunction f(t: string): i64 { const o: B = { s: \"\" }; const s: string = t + \"!\"; o.s = s; return o.s.length; }\nconsole.log(f(\"a\"));"
    ~owner:"f" Text_joined "local";
  (* Stored into a parameter's array: into the heap, the parameter not kept. *)
  let pushed = "function f(xs: string[], t: string): void { xs.push(t + \"!\"); }\nconst ys: string[] = [];\nf(ys, \"a\");\nconsole.log(ys.length);" in
  plant "pushed onto a parameter's array: into the heap" pushed ~owner:"f" Text_joined "into the heap";
  plant "its growth is the caller's block: into the heap" pushed ~owner:"f" Grown "into the heap";
  check "near miss: the parameter pushed onto is not kept" (not (kept pushed "f" 0));
  check "the parameter pushed is kept"
    (kept "function f(xs: string[], t: string): void { xs.push(t); }\nconst ys: string[] = [];\nf(ys, \"a\");\nconsole.log(ys.length);" "f" 1);
  plant "near miss: pushed onto a local array, local"
    "function f(t: string): i64 { const ys: string[] = []; ys.push(t + \"!\"); return ys.length; }\nconsole.log(f(\"a\"));" ~owner:"f" Text_joined "local";
  (* Written to a top-level binding a function reads. *)
  plant "written to a top-level binding: into a global"
    "let g: string = \"\";\nfunction f(t: string): void { g = t + \"!\"; }\nf(\"a\");\nconsole.log(g);" ~owner:"f" Text_joined "into a global";
  plant "near miss: a local binding" "function f(t: string): i64 { const h: string = t + \"!\"; return h.length; }\nconsole.log(f(\"a\"));" ~owner:"f" Text_joined "local";
  plant "pushed onto a top-level array: into a global"
    "const G: string[] = [];\nfunction f(t: string): void { G.push(t + \"!\"); }\nf(\"a\");\nconsole.log(G.length);" ~owner:"f" Text_joined "into a global";
  plant "a top-level binding no function reads is `_start`'s own: local"
    "let s: string = \"a\";\ns = s + \"b\";\nconsole.log(s);" ~owner:"_start" Text_joined "local";
  (* Passed down, and kept by a callee. *)
  plant "passed to a parameter its callee keeps nothing of"
    "function n(s: string): i64 { return s.length; }\nfunction f(t: string): i64 { return n(t + \"!\"); }\nconsole.log(f(\"a\"));" ~owner:"f" Text_joined "passed down";
  plant "near miss: the callee returns it"
    "function k(s: string): string { return s; }\nfunction f(t: string): i64 { return k(t + \"!\").length; }\nconsole.log(f(\"a\"));" ~owner:"f" Text_joined "passed down";
  plant "passed to a callee that pushes it onto a global's array: the link puts it in the global"
    "const G: string[] = [];\nfunction keep(xs: string[], s: string): void { xs.push(s); }\nfunction f(t: string): void { keep(G, t + \"!\"); }\nf(\"a\");\nconsole.log(G.length);"
    ~owner:"f" Text_joined "into a global";
  (* A recursive pair, iterated inside its component. *)
  let ring_text keep =
    Printf.sprintf
      "function a(s: string, n: number): %s { if (n <= 0) return %s; return b(s, n - 1); }\nfunction b(s: string, n: number): %s { return a(s, n); }\nfunction f(t: string): i64 { return %s; }\nconsole.log(f(\"x\"));"
      (if keep then "string" else "i64") (if keep then "s" else "s.length") (if keep then "string" else "i64") (if keep then "a(t + \"y\", 3).length" else "a(t + \"y\", 3)")
  in
  plant "a recursive pair that returns its parameter hands it back to f, which drops it" (ring_text true) ~owner:"f" Text_joined "passed down";
  check "both of the pair keep it" (kept (ring_text true) "a" 0 && kept (ring_text true) "b" 0);
  plant "near miss: a recursive pair that only reads it" (ring_text false) ~owner:"f" Text_joined "passed down";
  (* Printing keeps nothing (the plan's Q2). *)
  plant "printed: local" "function f(t: string): void { console.log(t + \"!\"); }\nf(\"a\");" ~owner:"f" Text_joined "local";
  (* A conditional joins its arms' classes. *)
  plant "a conditional's arms share a fate"
    "function f(b: boolean): number[] { const x: number[] = [1]; const y: number[] = [2]; return b ? x : y; }\nconsole.log(f(true).length);" ~owner:"f" Array_literal "returned; returned";
  (* kava's facts: a lent parameter is never kept, even when its class is
     a returned site's (the flow-insensitive case escapes.ml's comment
     names), and an owned value's handover is met. *)
  check_text "kava refuses `t = p` for a lent p, so the flow-insensitive alarm has no route through it today"
    (refusal_of "function k(lent p: string): string { let t: string = p; t = t + \"x\"; return t; }\nconst v: string = \"a\";\nconsole.log(k(lent v));")
    "kava refused: `p` is lent: it can't be handed over (line 1, column 54)";
  let lent = "function k(lent p: string): string { let t: string = p + \"x\"; return t; }\nfunction f(u: string): i64 { const v: string = u + \"!\"; return k(lent v).length; }\nconsole.log(f(\"a\"));" in
  check_text "the lent case compiles through escapes" (refusal_of lent) "compiled";
  check "a lent parameter is not kept, by kava's proof" (not (kept lent "k" 0));
  plant "an argument to a lent parameter is passed down" lent ~owner:"f" Text_joined "passed down";
  plant "an owned value returned: its handover"
    "function f(t: string): string { own let s: string = t + \"!\"; return s; }\nconsole.log(f(\"a\"));" ~owner:"f" Text_joined "returned";
  (* The refusals that come before escapes: each handover escapes.ml calls
     a form Lower_refusals refuses is refused by Lower_refusals first. *)
  check_text "a thrown owned value is refused before escapes runs" (refusal_of "own let s: number[] = [1];\nthrow s;\n")
    "kava refused: type: `throw` is refused in typed KavaScript, since a typed program catches nothing: return a value that says what went wrong, or let a trap stop the program (line 2, column 1)";
  check_text "an unpacked owned value is refused before escapes runs"
    (refusal_of "own let s: number[] = [1, 2];\nconst [x, y] = s;\nconsole.log(x, y);\n") "a destructuring";
  check_text "a captured owned value is refused before escapes runs"
    (refusal_of "own let s: number[] = [1];\nconst g = (): i64 => s.length;\nconsole.log(g());\n") "a function value (closures come later)";
  (* q223: a top-level function reading an owned top-level binding is, to
     kava, a capture (Captured, at the function's place); the lowering reads
     the global in place, so the handover is met at the function. The
     class's plant is test_programs/wasm/plants/owned-global-read-by-function.kava. *)
  check_text "an owned top-level array read by a top-level function compiles (its Captured handover met at the function)"
    (refusal_of "own const g: i64[] = [1, 2];\nfunction f(): i64 { return g.length; }\nconsole.log(f());\n") "compiled";
  check_text "near miss: a plain top-level array read by a top-level function compiles, with no handover"
    (refusal_of "const g: i64[] = [1, 2];\nfunction f(): i64 { return g.length; }\nconsole.log(f());\n") "compiled";
  (* Liveness: after a loop's site, what the back edge still reads. *)
  let carried = "function f(n: number): number {\n  let prev: number[] = [0];\n  let cur: number[] = [0];\n  for (let i: number = 0; i < n; i++) {\n    prev = cur;\n    cur = [i];\n  }\n  return prev[0] + cur[0];\n}\nconsole.log(f(3));" in
  check_text "after `cur = [i]` in its loop, prev is live (read past the loop) and cur is not (written)" (live_names ~nth:2 carried ~owner:"f" Array_literal) "prev";
  let scratch = "function f(n: number): number {\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    const a: number[] = [i];\n    t = t + a[0];\n  }\n  return t;\n}\nconsole.log(f(3));" in
  check_text "near miss: a scratch array's own name, written by it, is not live after it" (live_names scratch ~owner:"f" Array_literal) "";
  let outer = "function f(n: number): i64 {\n  let held: string = \"h\";\n  let t: i64 = 0;\n  for (let i: number = 0; i < n; i++) {\n    t = t + held.length;\n    held = \"g\";\n    for (let j: number = 0; j < 2; j++) {\n      const s: string = \"x\" + j;\n      t = t + s.length;\n    }\n  }\n  return t;\n}\nconsole.log(f(3));" in
  check_text "an inner loop's site sees what the outer loop's next pass reads first" (live_names outer ~owner:"f" Text_joined) "held";
  let outer_written = "function f(n: number): i64 {\n  let held: string = \"h\";\n  let t: i64 = 0;\n  for (let i: number = 0; i < n; i++) {\n    held = \"g\";\n    t = t + held.length;\n    for (let j: number = 0; j < 2; j++) {\n      const s: string = \"x\" + j;\n      t = t + s.length;\n    }\n  }\n  return t;\n}\nconsole.log(f(3));" in
  check_text "near miss: written before it is read on the next pass, it is not live" (live_names outer_written ~owner:"f" Text_joined) "";
  (* The page contract (Lower_exports.page_checked, which the lowering
     holds every module with exports to). *)
  check_text "a frame's push onto a `_start` array is refused"
    (page ~exports:[ "draw" ] "const HELD: number[] = [];\nfunction draw(t: number): number { HELD.push(t); return 1; }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `draw`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: a frame's own array is kept"
    (page ~exports:[ "draw" ] "function draw(t: number): number { const xs: number[] = []; xs.push(t); return toNumber(xs.length); }\nconsole.log(draw(1));") "kept";
  check_text "near miss: `_start`'s own push is kept"
    (page ~exports:[ "draw" ] "const HELD: number[] = [];\nHELD.push(1);\nfunction draw(t: number): number { return HELD[0] + t; }\nconsole.log(draw(1));") "kept";
  (* Two contexts: `_start` and the frames. A function `_start` calls to
     build a global and a frame calls for its own value is read as the
     frame calls it; the whole program's one unification joined its result
     with the global (campfire's vec3, queens' beat_event). *)
  let shared_maker frame_body =
    Printf.sprintf "type V = { x: number };\nfunction vec(x: number): V { return { x: x }; }\nconst ORIGIN: V = vec(0);\nlet LAST: V = ORIGIN;\nfunction draw(t: number): number { %s }\nconsole.log(draw(1));" frame_body
  in
  check_text "a maker `_start` uses for a global, called by a frame for its own value, is kept"
    (page ~exports:[ "draw" ] (shared_maker "const v: V = vec(t); return v.x + ORIGIN.x;")) "kept";
  check_text "near miss: the frame storing the maker's value in a global is refused"
    (page ~exports:[ "draw" ] (shared_maker "const v: V = vec(t); LAST = v; return v.x;"))
    "a value made during a page's call and kept where `_start`'s values live (a object literal in `vec`: returned, into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: a frame growing an array `_start` filled through a shared helper is refused"
    (page ~exports:[ "draw" ]
       "const HELD: number[] = [];\nfunction keep(t: number): void { HELD.push(t); }\nkeep(1);\nfunction draw(t: number): number { keep(t); return HELD[0]; }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `keep`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: the same helper called by `_start` alone is kept"
    (page ~exports:[ "draw" ]
       "const HELD: number[] = [];\nfunction keep(t: number): void { HELD.push(t); }\nkeep(1);\nfunction draw(t: number): number { return HELD[0] + t; }\nconsole.log(draw(1));")
    "kept";
  (* The frames' walk's stores: a value a frame stores into a block that
     may be `_start`'s is kept there; a block the frame's call made itself
     (a literal, or a function's answer that is always new) is not
     `_start`'s, whatever class it shares; a top-level binding's own value
     stored moves nothing a frame made. *)
  check_text "a frame storing its own value into a field of a `_start` object is refused"
    (page ~exports:[ "draw" ] "type V = { x: number };\ntype H = { v: V };\nconst G: H = { v: { x: 0 } };\nfunction draw(t: number): number { G.v = { x: t }; return G.v.x; }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a object literal in `draw`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: storing a top-level binding's own value there is kept"
    (page ~exports:[ "draw" ] "type V = { x: number };\ntype H = { v: V };\nconst G: H = { v: { x: 0 } };\nconst O: V = { x: 2 };\nfunction draw(t: number): number { G.v = O; return G.v.x + t; }\nconsole.log(draw(1));")
    "kept";
  check_text "a frame's own new object, one class with a global through a shared helper, written: kept"
    (page ~exports:[ "draw" ] "type V = { x: number };\ntype H = { v: V };\nconst G: H = { v: { x: 0 } };\nfunction pick(a: H, b: H, k: number): H { if (k > 0) return a; return b; }\nfunction draw(t: number): number { const mine: H = { v: { x: 1 } }; const h: H = pick(G, mine, t); mine.v = { x: t }; return h.v.x; }\nconsole.log(draw(1));")
    "kept";
  check_text "near miss: writing the helper's answer, which may be the global, is refused"
    (page ~exports:[ "draw" ] "type V = { x: number };\ntype H = { v: V };\nconst G: H = { v: { x: 0 } };\nfunction pick(a: H, b: H, k: number): H { if (k > 0) return a; return b; }\nfunction draw(t: number): number { const mine: H = { v: { x: 1 } }; const h: H = pick(G, mine, t); h.v = { x: t }; return h.v.x; }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a object literal in `draw`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "a frame pushing onto its own array, listed beside a global's: kept"
    (page ~exports:[ "draw" ] "const G: number[][] = [[1]];\nfunction draw(t: number): number { const mine: number[][] = []; const all: number[][][] = [G, mine]; mine.push([t]); return toNumber(all.length); }\nconsole.log(draw(1));")
    "kept";
  check_text "near miss: pushing onto each listed item, one of which is the global, is refused"
    (page ~exports:[ "draw" ] "const G: number[][] = [[1]];\nfunction draw(t: number): number { const mine: number[][] = []; const all: number[][][] = [G, mine]; for (const it of all) { it.push([t]); } return toNumber(all.length); }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a array literal in `draw`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "a frame's put into a `_start` Map grows its table there: refused"
    (page ~exports:[ "draw" ] "const M: Map<i32, number> = new Map();\nM.set(0, 1);\nfunction draw(t: number): number { M.set(toI32(t), 1); return toNumber(M.size); }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a Map or Set growth in `draw`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: a frame's put into its own Map is kept"
    (page ~exports:[ "draw" ] "const M: Map<i32, number> = new Map();\nM.set(0, 1);\nfunction draw(t: number): number { const mine: Map<i32, number> = new Map(); mine.set(toI32(t), 1); return toNumber(mine.size + M.size); }\nconsole.log(draw(1));")
    "kept";
  check_text "a frame's add into a `_start` Set: refused"
    (page ~exports:[ "draw" ] "const S: Set<i32> = new Set();\nfunction draw(t: number): number { S.add(toI32(t)); return toNumber(S.size); }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a Map or Set growth in `draw`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: `_start`'s own add is kept"
    (page ~exports:[ "draw" ] "const S: Set<i32> = new Set();\nS.add(1);\nfunction draw(t: number): number { return toNumber(S.size) + t; }\nconsole.log(draw(1));")
    "kept";
  check_text "an object a function always makes new, written by a frame: kept"
    (page ~exports:[ "draw" ] "type V = { x: number };\ntype H = { v: V };\nconst G: H = { v: { x: 0 } };\nfunction pick(a: H, b: H, k: number): H { if (k > 0) return a; return b; }\nfunction make(t: number): H { return { v: { x: t } }; }\nfunction draw(t: number): number { const m: H = make(t); const h: H = pick(G, m, t); m.v = { x: t }; return h.v.x; }\nconsole.log(draw(1));")
    "kept";
  check_text "near miss: a maker that may answer the global, its answer written, is refused"
    (page ~exports:[ "draw" ] "type V = { x: number };\ntype H = { v: V };\nconst G: H = { v: { x: 0 } };\nfunction pick(a: H, b: H, k: number): H { if (k > 0) return a; return b; }\nfunction make(t: number): H { if (t > 5) return G; return { v: { x: t } }; }\nfunction draw(t: number): number { const m: H = make(t); const h: H = pick(G, m, t); m.v = { x: t }; return h.v.x; }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a object literal in `make`: returned, into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  (* A parameter every call in the frames gives a new block (greatest
     fixed point, so a recursive helper's own pass-through stays new), its
     class one with a global's through another helper: corner's
     codes_digits. *)
  check_text "a recursive helper growing its parameter, which the frames give only a new array: kept"
    (page ~exports:[ "draw" ] "const G: number[] = [1];\nfunction fill(out: number[], n: number): void { if (n > 0) fill(out, n - 1); out.push(n); }\nfunction len(xs: number[]): number { return toNumber(xs.length); }\nfunction draw(t: number): number { const mine: number[] = []; fill(mine, 2); return len(mine) + len(G) + t; }\nconsole.log(draw(1));")
    "kept";
  check_text "near miss: a frame also giving it the global is refused"
    (page ~exports:[ "draw" ] "const G: number[] = [1];\nfunction fill(out: number[], n: number): void { if (n > 0) fill(out, n - 1); out.push(n); }\nfunction len(xs: number[]): number { return toNumber(xs.length); }\nfunction draw(t: number): number { const mine: number[] = []; fill(mine, 2); fill(G, 1); return len(mine) + len(G) + t; }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `fill`: into a global, into the heap); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: an export's own parameter is the page's, never new"
    (page ~exports:[ "draw" ] "const G: number[] = [1];\nfunction len(xs: number[]): number { return toNumber(xs.length); }\nfunction draw(xs: number[]): number { xs.push(1); return len(xs) + len(G); }\nconsole.log(draw([2]));")
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `draw`: into a global, into an array the page passed, into the heap); the page's heap reset would hand its bytes out again, so make it in `_start`, or grow it in a keep export";
  (* The keep set (Lower_exports' contract): an array a page passes an
     export lives below its mark, so only a keep export, called in the
     frame whose memory the page keeps, may grow one; another frame's
     growth of it is refused (test_programs/wasm/plants/exports-arrays.kava runs
     the kept one). *)
  let made_and = Printf.sprintf "function made(n: i64): number[] { const a: number[] = []; for (let i: i64 = 0; i < n; i++) a.push(1); return a; }\n%s\nconsole.log(made(1).length);" in
  let extend = made_and "function extend(a: number[]): number { a.push(2); return toNumber(a.length); }" in
  check_text "a later frame growing the array the page passed it is refused"
    (page ~keep:[ "made" ] ~exports:[ "made"; "extend" ] extend)
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `extend`: into an array the page passed, into the heap); the page's heap reset would hand its bytes out again, so make it in `_start`, or grow it in a keep export";
  check_text "near miss: the same growth in a keep export is kept"
    (page ~keep:[ "made"; "extend" ] ~exports:[ "made"; "extend" ] extend) "kept";
  check_text "an export growing its parameter, which shares no class with a global: refused"
    (page ~exports:[ "draw" ] "function draw(xs: number[]): number { xs.push(1); return toNumber(xs.length); }\nconsole.log(draw([2]));")
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `draw`: into an array the page passed, into the heap); the page's heap reset would hand its bytes out again, so make it in `_start`, or grow it in a keep export";
  check_text "near miss: writing its items in place traps only at the append"
    (trapped_appends ~exports:[ "draw" ] "function draw(xs: number[]): number { xs[0] = 1; return toNumber(xs.length); }\nconsole.log(draw([2]));") "line 1";
  check_text "near miss: a keep export's own store is the keep frame's block, never trapped"
    (trapped_appends ~keep:[ "draw" ] ~exports:[ "draw" ] "function draw(xs: number[]): number { xs[0] = 1; return toNumber(xs.length); }\nconsole.log(draw([2]));") "";
  let shared_grow frame_body = made_and (Printf.sprintf "function grow(a: number[]): number { a.push(3); return toNumber(a.length); }\nfunction frame(a: number[]): number { %s }" frame_body) in
  check_text "a keep export a later frame hands the page's array is refused"
    (page ~keep:[ "made"; "grow" ] ~exports:[ "made"; "grow"; "frame" ] (shared_grow "return grow(a);"))
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `grow`: into an array the page passed, into the heap); the page's heap reset would hand its bytes out again, so make it in `_start`, or grow it in a keep export";
  check_text "near miss: the later frame handing it its own new array is kept"
    (page ~keep:[ "made"; "grow" ] ~exports:[ "made"; "grow"; "frame" ] (shared_grow "const mine: number[] = []; return grow(mine) + toNumber(a.length);")) "kept";
  check_text "a page contract refusal leads with the contract, not a form not compiled yet"
    (page_lead_in ~exports:[ "made"; "extend" ] extend) "breaks the page contract";
  check_text "near miss: a boundary refusal is a form not compiled yet"
    (page_lead_in ~exports:[ "draw" ] "function draw(s: string): number { return 1; }\nconsole.log(draw(\"a\"));") "not compiled yet";
  check_text "a keep set naming no export is refused, naming what keep takes"
    (lowered_page ~keep:[ "draw" ] ~exports:[ "made" ] (made_and ""))
    "the keep export `draw`, which is not among the exports (keep names the exports the page calls in the frame whose memory it keeps)";
  check_text "near miss: a keep set naming an export compiles"
    (lowered_page ~keep:[ "made" ] ~exports:[ "made" ] (made_and "")) "compiled";
  (* The contract's runtime half: an item store appends at the length, which
     no fact bounds, so a page's store into an array a frame can't show it
     made keeps its in-place write and traps at its append
     (test_programs/wasm/plants/exports-page-append.kava runs both). *)
  let idx = "const G: number[] = [1, 2, 3];\nfunction grow(t: number): number { G[G.length] = t; return toNumber(G.length); }\nfunction clobber(t: number): number { const xs: number[] = []; for (let i: number = 0; i < 512; i++) xs.push(t); return toNumber(xs.length); }\nfunction sum(t: number): number { let s: number = 0; for (const v of G) s += v; return s + t; }\nconsole.log(sum(0));" in
  check_text "the review's idx_page compiles, its store at G's length trapping at the append"
    (lowered_page ~exports:[ "grow"; "clobber"; "sum" ] idx ^ "; " ^ trapped_appends ~exports:[ "grow"; "clobber"; "sum" ] idx) "compiled; line 2";
  check_text "near miss: an append to the frame's own array keeps its append"
    (trapped_appends ~exports:[ "appended" ] "function appended(t: number): number { const xs: number[] = []; for (let i: number = 0; i < t; i++) xs[xs.length] = t; return toNumber(xs.length); }\nconsole.log(appended(2));") "";
  check_text "near miss: a store `_start` makes is `_start`'s own, never trapped"
    (trapped_appends ~exports:[ "draw" ] "const G: number[] = [];\nfor (let i: number = 0; i < 3; i++) G[G.length] = i;\nfunction draw(t: number): number { return G[0] + t; }\nconsole.log(draw(1));") "";
  (* Receiver_writes, the one home of what a method writes into its
     receiver, answers every method the lowering compiles, so Escapes' one
     array-method arm and its collection methods never meet a compiled
     method it can't judge. *)
  check_text "every method Lower_refusals compiles has a Receiver_writes answer"
    (String.concat " " (List.filter (fun key -> Receiver_writes.of_method key = None) Lower_refusals.compiled_methods)) "";
  check "near miss: a name the lowering doesn't compile has none" (Receiver_writes.of_method "copyWithin" = None);
  (* The lowering holds a module with exports to the contract. *)
  check_text "the lowering refuses a page breaking the contract"
    (lowered_page ~exports:[ "draw" ] "const HELD: number[] = [];\nfunction draw(t: number): number { HELD.push(t); return 1; }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `draw`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: the lowering compiles a page keeping it"
    (lowered_page ~exports:[ "draw" ] "const HELD: number[] = [1];\nfunction draw(t: number): number { const xs: number[] = []; xs.push(t); return HELD[0] + toNumber(xs.length); }\nconsole.log(draw(1));")
    "compiled";
  (* The corpus's pages: each one's frames keep the contract (corner's
     fonts built in `_start`; its codes_digits grows a parameter the
     frames give only new arrays, one class with REPLAY_CODES). *)
  let corpus_page name = page (read_text ("../test_programs/canvas/" ^ name ^ ".kava")) in
  check_text "campfire_page keeps the page contract" (corpus_page "campfire_page" ~exports:[ "buffer"; "draw" ]) "kept";
  check_text "queens_page keeps the page contract" (corpus_page "queens_page" ~exports:[ "state_numbers"; "plan_numbers" ]) "kept";
  check_text "corner_page keeps the page contract" (corpus_page "corner_page" ~exports:[ "buffer"; "draw" ]) "kept";
  check_text "a frame storing a global's value into its own object is kept"
    (page ~exports:[ "draw" ]
       "type W = { xs: number[] };\nconst G: number[] = [1];\nfunction draw(t: number): number { const w: W = { xs: G }; return w.xs[0] + t; }\nconsole.log(draw(1));")
    "kept";
  (* The review's holes. (a)-(d): a callee's use of a parameter's contents
     comes back to the caller's argument's contents. *)
  let callee_contents callee use =
    Printf.sprintf "%s\nfunction f(t: string): i64 { const s: string = t + \"!\"; return %s; }\nconsole.log(f(\"a\"));" callee use
  in
  plant "(a) a callee returning its parameter's item keeps it"
    (callee_contents "function first(xs: string[]): string { return xs[0]; }" "first([s]).length") ~owner:"f" Text_joined "passed down";
  plant "(a) f returning what first returns returns s"
    "function first(xs: string[]): string { return xs[0]; }\nfunction f(t: string): string { const s: string = t + \"!\"; return first([s]); }\nconsole.log(f(\"a\"));" ~owner:"f" Text_joined "returned";
  plant "(a) near miss: a callee reading its parameter's item keeps nothing"
    (callee_contents "function first(xs: string[]): i64 { return xs[0].length; }" "first([s])") ~owner:"f" Text_joined "passed down";
  plant "(b) a callee pushing its parameter's item into another parameter: the caller's out holds it"
    "function mv(a: string[], b: string[]): void { b.push(a[0]); }\nfunction f(out: string[], t: string): void { const s: string = t + \"!\"; mv([s], out); }\nconst G: string[] = [];\nf(G, \"a\");\nconsole.log(G[0]);"
    ~owner:"f" Text_joined "into the heap";
  plant "(b) near miss: pushing a new string made of it keeps nothing"
    "function mv(a: string[], b: string[]): void { b.push(a[0] + \"?\"); }\nfunction f(out: string[], t: string): void { const s: string = t + \"!\"; mv([s], out); }\nconst G: string[] = [];\nf(G, \"a\");\nconsole.log(G[0]);"
    ~owner:"f" Text_joined "passed down";
  plant "(c) a callee wrapping its parameter's item in a returned object keeps it"
    ("type B = { k: string };\n" ^ callee_contents "function wrap(xs: string[]): B { return { k: xs[0] }; }" "wrap([s]).k.length") ~owner:"f" Text_joined "passed down";
  plant "(c) near miss: wrapping a constant keeps nothing"
    ("type B = { k: string };\n" ^ callee_contents "function wrap(xs: string[]): B { return { k: \"c\" }; }" "wrap([s]).k.length") ~owner:"f" Text_joined "passed down";
  plant "(d) a callee writing its parameter's item to a global keeps it there"
    ("let G: string = \"\";\n" ^ callee_contents "function save(xs: string[]): i64 { G = xs[0]; return 0; }" "save([s])") ~owner:"f" Text_joined "into a global";
  plant "(d) near miss: writing a new string keeps nothing of it"
    ("let G: string = \"\";\n" ^ callee_contents "function save(xs: string[]): i64 { G = xs[0] + \"?\"; return 0; }" "save([s])") ~owner:"f" Text_joined "passed down";
  check_text "kava refuses writing an inout parameter, so escapes' mark for it is only a guard"
    (refusal_of "function reset(inout xs: number[]): void { xs = [7, 8]; }\nfunction f(): number { let a: number[] = [1]; reset(inout a); return a[0]; }\nconsole.log(f());")
    "kava refused: `xs` is lent for change (`inout`): a new value wouldn't reach the caller, so change it in place (line 1, column 44)";
  plant "near miss: a value only read into an inout parameter's item is local"
    "function reset(inout xs: number[]): void { const ys: number[] = [7, 8]; xs[0] = ys[0]; }\nfunction f(): number { let a: number[] = [1]; reset(inout a); return a[0]; }\nconsole.log(f());" ~owner:"reset" Array_literal "local";
  (* A callee linking two parameters links its caller's arguments: o,
     pushed into l by put, reaches G through l's items. *)
  let via to_global =
    Printf.sprintf
      "type B = { k: string };\nconst G: B[] = [];\nfunction put(c: B[], o: B): void { c.push(o); }\nfunction f(t: string): i64 { const o: B = { k: t + \"!\" }; const l: B[] = []; put(l, o); for (const x of l) { %s } return l.length; }\nf(\"a\");\nconsole.log(G.length);"
      (if to_global then "G.push(x);" else "console.log(x.k);")
  in
  plant "a value a callee links into another argument reaches a global through it" (via true) ~owner:"f" Object_literal "into a global";
  plant "near miss: the other argument's items never reach a global" (via false) ~owner:"f" Object_literal "passed down";
  plant "the linked value's own contents reach the global too" (via true) ~owner:"f" Text_joined "into a global";
  (* The second review's programs: a path through a forwarder, a
     parameter aliasing two of its own fields, recursive rotations, and
     liveness past break, switch and an inner loop. *)
  let deep forwarded = Printf.sprintf "type B = { k: string };\nconst G: string[] = [];\nfunction keep(xs: B[]): void { for (const b of xs) { G.push(b.k); } }\nfunction g(xs: B[]): void { keep(xs); }\nfunction h(): void { const t: string = \"a\" + G.length; const o: B = { k: t }; const xs: B[] = [o]; %s(xs); }\nh();\nconsole.log(G[0]);" (if forwarded then "g" else "keep") in
  plant "q/a: a field of an item, through a forwarder, into a global" (deep true) ~owner:"h" Text_joined "into a global";
  plant "q/b: the same, called directly" (deep false) ~owner:"h" Text_joined "into a global";
  plant "q/c: an item through a forwarder into a global"
    "const G: string[] = [];\nfunction keep(xs: string[]): void { for (const x of xs) { G.push(x); } }\nfunction g(xs: string[]): void { keep(xs); }\nfunction h(): void { const t: string = \"a\" + G.length; const xs: string[] = [t]; g(xs); }\nh();\nconsole.log(G[0]);"
    ~owner:"h" Text_joined "into a global";
  let alias first second = Printf.sprintf "type P = { x: string, y: string };\nconst G: string[] = [];\nfunction m(o: P): void { o.%s = o.%s; G.push(o.%s); }\nfunction h(): void { const s: string = \"a\" + G.length; const o: P = { %s: \"\", %s: s }; m(o); }\nh();\nconsole.log(G[0]);" first second first first second in
  plant "q/d: a parameter aliasing two of its fields, x = y" (alias "x" "y") ~owner:"h" Text_joined "into a global";
  plant "q/e: the same, y = x" (alias "y" "x") ~owner:"h" Text_joined "into a global";
  check_text "q/f: the aliased field's reader holds the value"
    (holder_names "type P = { x: string, y: string };\nfunction m(o: P): void { o.x = o.y; }\nfunction f(n: number): number {\n  let u: string = \"\";\n  for (let i: number = 0; i < n; i++) {\n    const s: string = \"a\" + i;\n    const o: P = { x: \"\", y: s };\n    m(o);\n    if (i % 2 === 0) { u = o.x; }\n  }\n  return toNumber(u.length);\n}\nconsole.log(f(3));" ~owner:"f" Text_joined)
    "o s u";
  plant "q/g: appended after it went through a forwarder into a global"
    "const G: string[] = [];\nfunction keep(xs: string[]): void { for (const x of xs) { G.push(x); } }\nfunction g(xs: string[]): void { keep(xs); }\nfunction h(n: number): number { let s: string = \"a\" + n; const xs: string[] = [s]; g(xs); s += \"b\"; return toNumber(s.length); }\nconsole.log(h(1));\nconsole.log(G[0]);"
    ~owner:"h" Text_appended "into a global";
  check_text "r/h: a recursive rotation's push reaches the caller's array: z holds s"
    (holder_names "function rot(a: string[], b: string[], c: string[], s: string, n: number): void {\n  if (n > 0) { rot(b, c, a, s, n - 1); } else { a.push(s); }\n}\nfunction f(n: number): number {\n  const z: string[] = [];\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    const s: string = \"a\" + i;\n    rot([], [], z, s, 2);\n  }\n  for (const q of z) { t = t + toNumber(q.length); }\n  return t;\n}\nconsole.log(f(3));" ~owner:"f" Text_joined)
    "(for-of) a b c q s z";
  plant "r/i: a rotation that pushes into a global"
    "const G: string[][] = [];\nfunction rot(a: string[], b: string[], c: string[], s: string, n: number): void {\n  if (n > 0) { rot(b, c, a, s, n - 1); } else { a.push(s); G.push(c); }\n}\nfunction f(n: number): i64 {\n  for (let i: number = 0; i < n; i++) {\n    const s: string = \"a\" + i;\n    const x: string[] = [];\n    rot(x, [], [], s, 1);\n  }\n  return G.length;\n}\nconsole.log(f(3));"
    ~owner:"f" Text_joined "into a global";
  check_text "r/j: a for-of over a field the body rewrites: its hidden iterable is live"
    (live_names "type O = { xs: string[] };\nfunction f(n: number): number {\n  const o: O = { xs: [\"a\"] };\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    for (const x of o.xs) {\n      o.xs = [x + \"b\"];\n      t = t + toNumber(x.length);\n    }\n  }\n  return t;\n}\nconsole.log(f(3));" ~owner:"f" Array_literal)
    "(for-of) o x";
  check_text "r/k: past a break and a continue, last is live"
    (live_names "function f(n: number): number {\n  let last: string = \"\";\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    const s: string = \"a\" + i;\n    if (i > 5) { last = s; break; }\n    if (i > 2) { last = s; continue; }\n    t = t + 1;\n  }\n  return t + toNumber(last.length);\n}\nconsole.log(f(9));" ~owner:"f" Text_joined)
    "last";
  check_text "r/l: past a switch's fall-through, keep is live"
    (live_names "function f(n: number): number {\n  let keep: string[] = [];\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    const s: string = \"a\" + i;\n    switch (i % 3) {\n      case 0: keep = [s]; break;\n      case 1: t = t + 1;\n      default: t = t + 2;\n    }\n  }\n  for (const k of keep) { t = t + toNumber(k.length); }\n  return t;\n}\nconsole.log(f(9));" ~owner:"f" Text_joined)
    "keep";
  check_text "r/m: an inner loop's site, hold read after it"
    (live_names "function f(n: number): number {\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    let hold: string[] = [];\n    for (let j: number = 0; j < n; j++) {\n      const s: string = \"a\" + j;\n      if (j === 0) { hold = [s]; }\n    }\n    for (const h of hold) { t = t + toNumber(h.length); }\n  }\n  return t;\n}\nconsole.log(f(3));" ~owner:"f" Text_joined)
    "hold";
  plant "s/d: a conditional's arm returned" "function f(n: number): string { const s: string = \"a\" + n; const t: string = n > 0 ? s : \"z\"; return t; }\nconsole.log(f(1));" ~owner:"f" Text_joined "returned";
  check_text "s/a: `s || \"z\"` is refused before escapes runs" (refusal_of "function f(n: number): string { const s: string = \"a\" + n; return s || \"z\"; }\nconsole.log(f(1));") "`&&` or `||` of values that are not booleans";
  check_text "s/b: String(s) of a string is refused before escapes runs" (refusal_of "function f(n: number): string { const s: string = \"a\" + n; const t: string = String(s); return t; }\nconsole.log(f(1));")
    "`String` of a value that is not a number or an integer";
  check_text "s/c: `t ||= s` is refused before escapes runs" (refusal_of "function f(n: number): string { const s: string = \"a\" + n; let t: string = \"\"; t ||= s; return t; }\nconsole.log(f(1));") "this compound assignment";
  check_text "s/e: toString is refused before escapes runs" (refusal_of "function f(n: number): string { const s: string = \"a\" + n; const t: string = s.toString(); return t; }\nconsole.log(f(1));")
    "the string method `toString` of 0 arguments (W5 lowers length, slice, charCodeAt, indexOf, includes and indexOfFrom; String_methods trim, toUpperCase, toLowerCase, repeat, padEnd, replaceAll and split)";
  (* The third review: O2's question answered at the end of the statement,
     with "never escapes" inside it. *)
  let c4 operand = Printf.sprintf "function f(n: number): number {\n  let cur: string = \"start\";\n  for (let i: number = 0; i < n; i++) {\n    %s\n    console.log(cur);\n  }\n  return 0;\n}\nconsole.log(f(3));"
      (if operand then "const row: string[] = [cur, \"c\" + i];\n    cur = row[1];\n    console.log(row[0]);" else "const c: string = \"c\" + i;\n    cur = c;")
  in
  check_text "c4: the previous value sits in the array the statement builds (row lives on): kept" (freeable (c4 true) ~owner:"f" Text_joined) "kept";
  check_text "c4 near miss: a plain declaration of the site: freeable after it" (freeable (c4 false) ~owner:"f" Text_joined) "freeable";
  let c1 operand = Printf.sprintf "function pick(a: string, b: string): string { console.log(a); return b; }\nfunction f(n: number): number {\n  let cur: string = \"start\";\n  for (let i: number = 0; i < n; i++) {\n    cur = %s;\n  }\n  return 0;\n}\nconsole.log(f(3));"
      (if operand then "pick(cur, \"c\" + i)" else "\"c\" + i")
  in
  check_text "c1: the previous value is an earlier operand, and cur, not the site's whole target, reads it again: kept" (freeable (c1 true) ~owner:"f" Text_joined) "kept";
  check_text "c1 near miss: `cur = \"c\" + i`, the site its whole value: freeable" (freeable (c1 false) ~owner:"f" Text_joined) "freeable";
  let b8 to_global = Printf.sprintf "let G: string = \"\";\nfunction show(): void { console.log(G); }\nlet s: string = \"\";\nfor (let i: number = 0; i < 3; i++) {\n  s = \"a\" + i;\n  %s\n}\nshow();\nconsole.log(s);"
      (if to_global then "if (i === 0) { G = s; }" else "console.log(s);")
  in
  check_text "b8: a global a callee reads holds it, which liveness can't see: kept" (freeable (b8 true) ~owner:"_start" Text_joined) "kept";
  check_text "b8 near miss: no global holds it: freeable" (freeable (b8 false) ~owner:"_start" Text_joined) "freeable";
  check_text "a push's growth is never asked to free" (freeable "function f(n: number): i64 {\n  const keep: string[] = [];\n  for (let i: number = 0; i < n; i++) {\n    keep.push(\"x\" + i);\n  }\n  return keep.length;\n}\nconsole.log(f(3));" ~owner:"f" Grown) "kept";
  (* A literal whose every part the statement makes: its nested sites go
     at the statement's end too (fresh_parts), inside a loop; beside one
     part that names the binding's older block, and the same nested site
     in a declaration outside a loop. *)
  let reassigned b = Printf.sprintf "type V = { x: number, y: number };\ntype P = { a: V, b: V };\nfunction written(v: V): void { v.x = 0; }\nfunction f(n: number): number {\n  let g: P = { a: { x: 0, y: 0 }, b: { x: 0, y: 0 } };\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    g = { a: { x: i, y: 1 }, b: %s };\n    t = t + g.a.x + g.b.y;\n  }\n  return t + g.b.x;\n}\nconsole.log(f(3));" b in
  check_text "a nested literal of a value made whole by its statement, in a loop: freeable" (freeable ~nth:4 (reassigned "{ x: 2, y: i }") ~owner:"f" Object_literal) "freeable";
  check_text "near miss: a field reads the binding's older block (`b: g.b`): kept" (freeable ~nth:4 (reassigned "g.b") ~owner:"f" Object_literal) "kept";
  check_text "near miss: the same nested literal in a declaration outside a loop: kept" (freeable ~nth:1 (reassigned "{ x: 2, y: i }") ~owner:"f" Object_literal) "kept";
  (* (e)-(h): what may hold a site's value includes its containers and a
     for-of's hidden iterable. *)
  let kept_in_loop pushed = Printf.sprintf "function f(n: number): i64 {\n  const keep: %s = [];\n  for (let i: number = 0; i < n; i++) {\n    const s: string = \"x\" + i;\n    keep.push(%s);\n  }\n  return keep.length;\n}\nconsole.log(f(3));" (if pushed then "string[]" else "i64[]") (if pushed then "s" else "s.length") in
  check_text "(e) `keep.push(s)` in a loop: keep holds s's site" (holder_names (kept_in_loop true) ~owner:"f" Text_joined) "keep s";
  check_text "(e) near miss: `keep.push(s.length)`: s alone" (holder_names (kept_in_loop false) ~owner:"f" Text_joined) "s";
  let last_v wrapped = Printf.sprintf "type P = { v: number[] };\nfunction f(n: number): number {\n  let last: P = { v: [0] };\n  for (let i: number = 0; i < n; i++) {\n    const cur: number[] = [i];\n    last = { v: %s };\n  }\n  return last.v[0];\n}\nconsole.log(f(3));" (if wrapped then "cur" else "[cur[0]]") in
  check_text "(f) `last = { v: cur }`: last holds cur's site" (holder_names ~nth:1 (last_v true) ~owner:"f" Array_literal) "cur last";
  check_text "(f) near miss: `last = { v: [cur[0]] }`: cur alone" (holder_names ~nth:1 (last_v false) ~owner:"f" Array_literal) "cur";
  let append_after pushed = Printf.sprintf "function f(n: number): i64 {\n  const arr: string[] = [];\n  let s: string = \"a\" + n;\n  for (let i: number = 0; i < n; i++) {\n    arr.push(%s);\n    s += \"c\";\n  }\n  return arr[0].length;\n}\nconsole.log(f(3));" (if pushed then "s" else "s + \"\"") in
  check_text "(g) `arr.push(s); s += \"c\"`: arr holds the appended string" (holder_names (append_after true) ~owner:"f" Text_appended) "arr s";
  check_text "(g) near miss: `arr.push(s + \"\")`: s alone" (holder_names (append_after false) ~owner:"f" Text_appended) "s";
  let for_of reassigned = Printf.sprintf "function f(n: number): number {\n  let xs: number[] = [0, 0];\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    %s {\n      xs = [x + 1, x + 2];\n      t = t + x;\n    }\n  }\n  return t;\n}\nconsole.log(f(3));" (if reassigned then "for (const x of xs)" else "for (let x: number = 0; x < 2; x++)") in
  check_text "(h) a for-of whose iterable is reassigned inside it: its hidden iterable is live (xs, the target, is not)" (live_names ~nth:1 (for_of true) ~owner:"f" Array_literal) "(for-of)";
  check_text "(h) near miss: a counted loop has no hidden iterable" (live_names ~nth:1 (for_of false) ~owner:"f" Array_literal) "";
  check_text "(h) the hidden iterable may hold the site's value" (holder_names ~nth:1 (for_of true) ~owner:"f" Array_literal) "(for-of) xs";
  (* Pass_reset. *)
  let fn body = "function f(n: i32): number {\n  let t: number = 0;\n" ^ body ^ "  return t;\n}\nconsole.log(f(3));\n" in
  reset "dropped each pass: an array, a string, an object" ~owner:"f"
    (fn "  for (let i: i32 = 0; i < n; i++) {\n    const a: number[] = [1, 2];\n    const s: string = \"x\" + i;\n    const o: { k: number } = { k: 1 };\n    t = t + a[0] + toNumber(s.length) + o.k;\n  }\n")
    "proved";
  reset "near miss: one value of several kept past the pass" ~owner:"f"
    (fn "  const keep: number[][] = [];\n  for (let i: i32 = 0; i < n; i++) {\n    const a: number[] = [1, 2];\n    const b: number[] = [3];\n    keep.push(b);\n    t = t + a[0];\n  }\n  t = t + toNumber(keep.length);\n")
    "kept";
  reset "near miss: carried to the next pass" ~owner:"f"
    (fn "  let last: string = \"\";\n  for (let i: i32 = 0; i < n; i++) {\n    last = \"x\" + i;\n  }\n  t = toNumber(last.length);\n")
    "kept";
  reset "nested: both proved, and an inner loop growing the outer pass's array kept" ~owner:"f"
    (fn "  for (let i: i32 = 0; i < n; i++) {\n    const row: number[] = [];\n    for (let j: i32 = 0; j < n; j++) row.push(j);\n    for (let j: i32 = 0; j < n; j++) {\n      const c: number[] = [j];\n      t = t + c[0];\n    }\n    t = t + row[0];\n  }\n")
    "proved kept proved";
  reset "break, continue and a return inside a proved loop" ~owner:"f"
    (fn "  for (let i: i32 = 0; i < n; i++) {\n    const a: number[] = [i];\n    if (i === 1) continue;\n    if (i === 5) break;\n    if (i === 7) return a[0];\n    t = t + a[0];\n  }\n")
    "proved";
  reset "a callee's returned value dropped in the pass" ~owner:"_start"
    (* w writes a field, so { x } is no value record (Value_records), whose
     calls would answer slots and allocate nothing. *)
    "function p(i: i32): { x: i32 } {\n  return { x: i };\n}\nfunction w(o: { x: i32 }): void {\n  o.x = 0;\n}\nlet t: i32 = 0;\nfor (let i: i32 = 0; i < 9; i++) {\n  const q: { x: i32 } = p(i);\n  t = t + q.x;\n}\nconsole.log(t);\n"
    "proved";
  reset "near miss: a callee keeping its argument in a global" ~owner:"_start"
    "const kept: number[][] = [];\nfunction k(a: number[]): void {\n  kept.push(a);\n}\nfor (let i: i32 = 0; i < 9; i++) {\n  k([1]);\n}\nconsole.log(kept.length);\n"
    "kept";
  reset "near miss: an item store, which may grow" ~owner:"f"
    (fn "  for (let i: i32 = 0; i < n; i++) {\n    const a: number[] = [1];\n    a[1] = 2;\n    t = t + a[0];\n  }\n")
    "kept";
  reset "near miss: a pass that allocates nothing" ~owner:"f" (fn "  for (let i: i32 = 0; i < n; i++) t = t + 1;\n") "kept";
  guarded "an append site inside a proved loop: freeable, so no slot" (fun () ->
      check_text "an append site inside a proved loop: freeable, so no slot"
        (String.concat "," (List.map (fun (ok, inside) -> Printf.sprintf "%b/%b" ok inside)
           (freeable_in_proved (fn "  for (let i: i32 = 0; i < n; i++) {\n    let w: string = \"a\";\n    w = w + \"b\";\n    t = t + toNumber(w.length);\n  }\n"))))
        "true/true");
  (* Scalar_sites: a site that qualifies beside a near miss for each condition. *)
  let sf body = "function f(n: i32): i32 {\n" ^ body ^ "}\nconsole.log(f(3));\n" in
  (* A function that writes { x }'s and { in, k }'s fields, never called: so
     neither is a value record (Value_records), and a plant that keeps no
     write of its own still tests Scalar_sites, not the slots. *)
  let written = "function written(o: { x: i32 }, p: { in: { x: i32 }, k: i32 }): void {\n  o.x = 0;\n  p.k = 0;\n}\n" in
  scalar "read, set, stepped, `+=` and copied through a plain name: replaced"
    (sf "  const o: { x: i32, y: i32 } = { x: n, y: 2 };\n  const q: { x: i32, y: i32 } = o;\n  q.x = q.x + 1;\n  o.y++;\n  o.x += 3;\n  return o.x + q.y;\n")
    "f {x, y} replaced";
  scalar "near miss: returned (Escapes: not Local)"
    ("function f(n: i32): { x: i32 } {\n  const o: { x: i32 } = { x: n };\n  return o;\n}\nconsole.log(f(3).x);\n" ^ written) "";
  scalar "near miss: passed to a call (Escapes: Passed_down)"
    ("function g(p: { x: i32 }): i32 {\n  return p.x;\n}\n" ^ sf "  const o: { x: i32 } = { x: n };\n  return g(o);\n" ^ written) "";
  scalar "near miss: its identity asked (`===`)"
    (sf "  const o: { x: i32 } = { x: n };\n  const q: { x: i32 } = o;\n  return q === o ? o.x : 0;\n") "";
  scalar "near miss: tested for truth"
    (sf "  const o: { x: i32 } = { x: n };\n  if (o) return o.x;\n  return 0;\n") "";
  scalar "near miss: stored as an array's item"
    (sf "  const o: { x: i32 } = { x: n };\n  const a: { x: i32 }[] = [o];\n  return a[0].x;\n" ^ written) "";
  scalar "near miss: stored into another object's field (the outer one replaced)"
    (sf "  const o: { x: i32 } = { x: n };\n  const w: { in: { x: i32 }, k: i32 } = { in: o, k: 1 };\n  return w.in.x + w.k;\n" ^ written) "f {in, k} replaced";
  scalar "near miss: a binding with two literals as sources"
    (sf "  let o: { x: i32 } = { x: n };\n  if (n > 1) o = { x: 2 };\n  return o.x;\n" ^ written) "";
  scalar "near miss: a binding given a conditional's object"
    (sf "  const a: { x: i32 } = { x: n };\n  const c: { x: i32 } = n > 1 ? a : a;\n  return c.x;\n" ^ written) "";
  scalar "a field holding an array: the object replaced, the array kept"
    (sf "  const a: i32[] = [n];\n  const p: { arr: i32[], k: i32 } = { arr: a, k: n };\n  return p.arr[0] + p.k;\n") "f {arr, k} replaced";
  scalar "a string field's `+=` in a loop, and a held array pushed: both replaced"
    ("function texts(n: i32): string {\n  const t: { s: string, on: boolean } = { s: \"a\", on: false };\n  for (let i: i32 = 0; i < n; i++) {\n    t.s += \"b\" + i;\n    t.on = !t.on;\n  }\n  return t.s;\n}\n"
     ^ "function held(n: i32): i64 {\n  const xs: i32[] = [n];\n  const p: { arr: i32[], k: i32 } = { arr: xs, k: n };\n  p.arr.push(7);\n  return p.arr.length;\n}\nconsole.log(texts(3), held(5));\n")
    "texts {s, on} replaced\nheld {arr, k} replaced";
  scalar "in a loop, its group one binding: replaced"
    (sf "  let t: i32 = 0;\n  for (let i: i32 = 0; i < n; i++) {\n    const p: { x: i32 } = { x: i };\n    t = t + p.x;\n  }\n  return t;\n" ^ written) "f {x} replaced";
  scalar "near miss: in a loop, its group two bindings (made again while a copy may hold the last)"
    (sf "  let t: i32 = 0;\n  for (let i: i32 = 0; i < n; i++) {\n    const p: { x: i32 } = { x: i };\n    const q: { x: i32 } = p;\n    t = t + q.x;\n  }\n  return t;\n" ^ written) "";
  scalar "near miss: the same two bindings outside a loop: replaced"
    (sf "  const p: { x: i32 } = { x: n };\n  const q: { x: i32 } = p;\n  return q.x;\n" ^ written) "f {x} replaced";
  (* Closures don't compile yet (Lower_refusals and Escapes refuse them),
     so these build the arrow into an analysed tree by hand: Escapes' facts
     are the closure-free program's, and the arrow holds its own nodes. *)
  guarded "an arrow reading `o.x` keeps o allocated; a literal inside an arrow is never replaced" (fun () ->
      let read, facts, e = analysed "const o: { x: i32 } = { x: 1 };\nconsole.log(o.x);\n" in
      let arrow position statements : Ast.expression =
        Function { name = None; parameters = { names = []; binding = Plain }; locals = []; base = Binding.unminted; statements;
                   captures = true; form = Ordinary; position; number = 0 }
      in
      let decided statements =
        let tree = { read.compilers_tree with statements } in
        String.trim (Scalar_sites.dump (Scalar_sites.of_program { read with compilers_tree = tree } facts e))
      in
      match read.compilers_tree.statements with
      | [ (Declare _ as declared); (Expression (Call { arguments = [ Single (Member { position; _ } as field) ]; _ }) as printed) ] ->
          let arrow = arrow position in
          check_text "the closure-free program: replaced" (decided [ declared; printed ]) "_start {x} replaced";
          check_text "near miss: an arrow reading `o.x` keeps o allocated"
            (decided [ declared; printed; Expression (arrow [ Return field ]) ]) "";
          check_text "near miss: the literal inside an arrow is never replaced"
            (decided [ Expression (arrow [ declared; printed ]) ]) ""
      | _ -> raise (Stopped "the plant's tree is not a declaration then a print"));
  scalar "top-level code's own binding: replaced" "const o: { x: i32 } = { x: 1 };\nconsole.log(o.x);\n" "_start {x} replaced";
  scalar "near miss: a top-level binding a function reads (Escapes: into a global)"
    "const o: { x: i32 } = { x: 1 };\nfunction f(): i32 {\n  return o.x;\n}\nconsole.log(f());\n" "";
  scalar "a field's integer `+=`, its trap kept: replaced"
    "const o: { n: i32 } = { n: 2147483000 };\no.n += 1000;\nconsole.log(o.n);\n" "_start {n} replaced";
  reset "a pass whose only allocation is a replaced literal: nothing to hand back" ~owner:"f"
    (fn "  for (let i: i32 = 0; i < n; i++) {\n    const o: { k: number } = { k: 1 };\n    t = t + o.k;\n  }\n")
    "kept";
  (* Value_records: which record types are values, each rule beside its
     near miss; rocco's records held as values (the race's gate). *)
  let v1 = "type V = { x: number, y: number };\n" in
  let adder = "function add(a: V, b: V): V {\n  return { x: a.x + b.x, y: a.y + b.y };\n}\n" in
  let main_of body = "function main(): void {\n" ^ body ^ "}\nmain();\n" in
  values "a record only built, passed, returned and read: a value"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  const b: V = add(a, a);\n  console.log(b.x);\n") "{x, y} -> value";
  values "near miss: `===` of two"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  const b: V = add(a, a);\n  console.log(a === b);\n")
    "{x, y} -> reference: a use the allow-list doesn't name";
  values "near miss: a field written"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  a.x = 3;\n  console.log(add(a, a).x);\n")
    "{x, y} -> reference: a field written";
  values "near miss: a string field"
    ("type V = { x: number, s: string };\n" ^ main_of "  const a: V = { x: 1, s: \"a\" };\n  console.log(a.x);\n")
    "{s, x} -> reference: its field s is no scalar";
  values "near miss: a field of a reference record (its field written)"
    (v1 ^ "type W = { v: V, k: number };\n" ^ main_of "  const a: W = { v: { x: 1, y: 2 }, k: 3 };\n  a.v.x = 4;\n  console.log(a.k);\n")
    "{k, v} -> reference: its field v is a reference record\n{x, y} -> reference: a field written";
  values "near miss: 17 slots"
    ("type V = { a: number, b: number, c: number, d: number, e: number, f: number, g: number, h: number, i: number, j: number, k: number, l: number, m: number, n: number, o: number, p: number, q: number };\n"
     ^ main_of "  const v: V = { a: 1, b: 1, c: 1, d: 1, e: 1, f: 1, g: 1, h: 1, i: 1, j: 1, k: 1, l: 1, m: 1, n: 1, o: 1, p: 1, q: 1 };\n  console.log(v.q);\n")
    "{a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q} -> reference: 17 slots, past 16";
  values_unrefused "near miss: an argument of a builtin (console.log, which the lowering refuses for an object)"
    (v1 ^ main_of "  const a: V = { x: 1, y: 2 };\n  console.log(a);\n")
    "{x, y} -> reference: a use the allow-list doesn't name";
  values "near miss: a field written by `+=`"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  a.x += 3;\n  console.log(add(a, a).x);\n")
    "{x, y} -> reference: a field written";
  values "near miss: a field stepped (`++`)"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  a.y++;\n  console.log(add(a, a).x);\n")
    "{x, y} -> reference: a field written";
  values "near miss: a field written only in a function never called"
    (v1 ^ adder ^ "function never(v: V): void {\n  v.x = 0;\n}\n" ^ main_of "  const a: V = { x: 1, y: 2 };\n  console.log(add(a, a).x);\n")
    "{x, y} -> reference: a field written";
  (* The lowering refuses a comparator that writes, so this reads the rule
     before Lower_refusals. *)
  values_unrefused "near miss: a field written in a sort's comparator"
    (v1 ^ main_of "  const vs: V[] = [{ x: 2, y: 1 }, { x: 1, y: 2 }];\n  vs.sort((l, r) => {\n    l.y = 0;\n    return l.x - r.x;\n  });\n  console.log(vs[0].x);\n")
    "{x, y} -> reference: a field written";
  values "near miss: a Map's value"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  const m: Map<string, V> = new Map();\n  m.set(\"a\", add(a, a));\n  console.log(a.x);\n")
    "{x, y} -> reference: a use the allow-list doesn't name";
  values "near miss: walked out of a Map, never set into one"
    (v1 ^ adder ^ main_of "  const m: Map<string, V> = new Map();\n  let t: number = 0;\n  for (const v of m.values()) {\n    t = t + v.x;\n  }\n  console.log(add({ x: t, y: 1 }, { x: 1, y: 1 }).x);\n")
    "{x, y} -> reference: a walk of a Map or a Set, or a pattern, names one";
  values "a call whose record answer is dropped, a whole statement: still a value"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  add(a, a);\n  console.log(add(a, a).x);\n") "{x, y} -> value";
  values "two record types of one name set: a number field beside a written record's (every fields list read)"
    (v1 ^ "type A = { p: number, q: number };\ntype B = { p: V, q: number };\nfunction bump(v: V): void {\n  v.x = 1;\n}\n"
     ^ main_of "  const a: A = { p: 1, q: 2 };\n  const b: B = { p: { x: 1, y: 2 }, q: 3 };\n  bump(b.p);\n  console.log(a.p + b.q);\n")
    "{p, q} -> reference: its field p is a reference record\n{x, y} -> reference: a field written";
  values "near miss: one name set's second type holds a string"
    ("type A = { p: number, q: number };\ntype C = { p: string, q: number };\n"
     ^ main_of "  const a: A = { p: 1, q: 2 };\n  const c: C = { p: \"c\", q: 3 };\n  console.log(a.p + c.q);\n")
    "{p, q} -> reference: its field p is no scalar";
  values "rocco: Vector, Rotation and Pose are values"
    (read_text "../benchmark_kava_programs/rocco.kava")
    "{axes, locals, points, spins} -> reference: its field locals is no scalar\n{numbers, seed} -> reference: its field numbers is no scalar\n{position, rotation} -> value\n{w, x, y, z} -> value\n{x, y, z} -> value";
  (* Where a place holds an object: a flat form boxed (a site of its own),
     an item moved as the object it is (no site). *)
  plant "a call's answer in a reference record's field: boxed, a site of its own" ~owner:"main"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  const t: { v: V, s: string } = { v: add(a, a), s: \"t\" };\n  console.log(t.v.x, t.s);\n") Boxed "local";
  plant "near miss: a call's answer pushed onto an inline array: its slots stored, no box" ~owner:"main"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  const vs: V[] = [];\n  vs.push(add(a, a));\n  console.log(vs[0].x);\n") Boxed "";
  plant "an array whose set's arrays hold objects (an unshift): the answer pushed boxed" ~owner:"main"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  const vs: V[] = [];\n  vs.push(add(a, a));\n  vs.unshift(a);\n  console.log(vs[0].x);\n") Boxed "local; local";
  values "rule 6: an unshift makes the set's arrays hold objects"
    (v1 ^ adder ^ main_of "  const a: V = { x: 1, y: 2 };\n  const vs: V[] = [a];\n  vs.unshift(add(a, a));\n  console.log(vs[0].x);\n")
    "{x, y} -> value; its arrays hold objects: a use of its array rule 6 doesn't name";
  values "rule 6: a sort (its comparator's items objects)"
    (v1 ^ main_of "  const vs: V[] = [{ x: 2, y: 1 }, { x: 1, y: 2 }];\n  vs.sort((l, r) => l.x - r.x);\n  console.log(vs[0].x);\n")
    "{x, y} -> value; its arrays hold objects: a use of its array rule 6 doesn't name";
  values "rule 6: a store whose value is used"
    (v1 ^ main_of "  const vs: V[] = [{ x: 1, y: 2 }];\n  const v: V = { x: 3, y: 4 };\n  const w: V = (vs[0] = v);\n  console.log(w.x);\n")
    "{x, y} -> value; its arrays hold objects: a store used as a value";
  values "rule 6 near miss: a record of 16 slots, its array grown by pushes: inline"
    ("type S = { a: number, b: number, c: number, d: number, e: number, f: number, g: number, h: number, i: number, j: number, k: number, l: number, m: number, n: number, o: number, p: number };\n"
     ^ main_of "  const ss: S[] = [];\n  for (let q: number = 0; q < 100; q++) {\n    ss.push({ a: q, b: 1, c: 1, d: 1, e: 1, f: 1, g: 1, h: 1, i: 1, j: 1, k: 1, l: 1, m: 1, n: 1, o: 1, p: q });\n  }\n  console.log(ss[99].p);\n")
    "{a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p} -> value";
  values "rule 6: a spread of one"
    (v1 ^ main_of "  const vs: V[] = [{ x: 1, y: 2 }];\n  const ws: V[] = [...vs];\n  console.log(ws[0].x);\n")
    "{x, y} -> value; its arrays hold objects: a literal with a spread";
  values "rule 6 near miss: push, slice, length, items read and stored, a for-of: inline"
    (v1 ^ main_of "  const vs: V[] = [{ x: 1, y: 2 }];\n  vs.push({ x: 3, y: 4 });\n  vs[2] = vs[0];\n  const ws: V[] = vs.slice(0, 2);\n  let t: number = 0;\n  for (const v of ws) {\n    t = t + v.x;\n  }\n  console.log(t, vs.length);\n")
    "{x, y} -> value";
  plant "near miss: an item moved into another array: no box" ~owner:"main"
    (v1 ^ main_of "  const vs: V[] = [{ x: 1, y: 2 }];\n  const ws: V[] = [];\n  ws.push(vs[0]);\n  console.log(ws[0].x);\n") Boxed "";
  (* ---- Owned_frees: the owners, their handovers, and the block sites an
     owner may hold, left out of Escapes' frees; a string's site keeps them. *)
  let owned text = guarded text (fun () -> ()) ; let read, facts, e = analysed text in Owned_frees.dump (Owned_frees.of_program read facts e) e in
  let owned_plant what text expected = guarded what (fun () -> check_text what (owned text) expected) in
  let rows = "type R = { n: i32, s: string };\n" in
  owned_plant "an owned array of records: its literal and its records held, its string not"
    (rows ^ "function main(): void {\n  own const rs: R[] = [];\n  for (let i: i32 = 0; i < 3; i++) rs.push({ n: i, s: `r${i}` });\n  console.log(rs.length);\n}\nmain();\n")
    "owner main own const rs\nowner-held main array literal\nowner-held main object literal\n";
  owned_plant "near miss: a Plain array: no owner, nothing held"
    (rows ^ "function main(): void {\n  const rs: R[] = [];\n  for (let i: i32 = 0; i < 3; i++) rs.push({ n: i, s: `r${i}` });\n  console.log(rs.length);\n}\nmain();\n")
    "";
  owned_plant "an own parameter and an own result: handed over, held"
    (rows ^ "function made(i: i32): own R[] {\n  own const rs: R[] = [{ n: i, s: \"a\" }];\n  return rs;\n}\nfunction used(own rs: R[]): i64 {\n  return rs.length;\n}\nfunction main(): void {\n  own const got = made(1);\n  console.log(used(own got));\n}\nmain();\n")
    "owner made own const rs\nowner used own rs\nowner main own const got\nhandover rs 4:10 -> returned\nhandover got 11:24 -> an own argument\nowner-held made array literal\nowner-held made object literal\n";
  (* The review's finding 5: one helper lent an owned array and a Plain
     temporary joins their classes in Escapes; the temporary's site is read
     by the program's words, so it keeps Escapes' free. *)
  owned_plant "near miss: a Plain temporary lent to the owned array's helper stays Escapes'"
    "function sum(lent xs: i32[]): i64 {\n  return xs.length;\n}\nfunction main(): void {\n  own const os: i32[] = [1, 2];\n  const ps: i32[] = [3];\n  console.log(sum(lent os) + sum(lent ps));\n}\nmain();\n"
    "owner main own const os\nowner-held main array literal\n";
  owned_plant "an owned Map's value and an owned record's field, stored after"
    (rows ^ "function main(): void {\n  own const m: Map<string, R[]> = new Map();\n  m.set(\"a\", [{ n: 1, s: \"x\" }]);\n  own let r: R = { n: 0, s: \"y\" };\n  r = { n: 2, s: \"z\" };\n  console.log(m.size, r.n);\n}\nmain();\n")
    "owner main own const m\nowner main own r\nowner-held main Map or Set\nowner-held main array literal\nowner-held main object literal\nowner-held main object literal\nowner-held main object literal\n";
  (* Growth. *)
  grows "a loop in each function of a call chain" loop_chain 40;
  grows "a call chain" call_chain 40;
  grows "a recursive ring" ring 40;
  grows "nested loops" nested 6;
  grows "`s +=` sites" appends 100;
  grows "nested contents" nested_contents 6;
  grows "linked parameters down a call chain" linked_chain 40;
  grows "linked parameters round a ring" linked_ring 40;
  grows "a wide record shared by many functions" wide 5;
  lowering_grows "a wide record shared by many functions" wide ~n:40;
  (* Each node's kind found once (Node_kinds' memo): asked again at each
     `+` of the chain it cost 3^n, and walked again n^2 / 2. *)
  lowering_grows "a callee of many string[] parameters, summed back" many_params ~n:8;
  Printf.printf "WASM ESCAPES: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
