(* The wasm lowering's escape and liveness facts (wasm/lowering/escapes.ml,
   liveness.ml; W8's L2): a plant for each escape rule beside its near
   miss, kava's ownership facts read, the refusals that come before the
   analysis, the page contract's check, and the two analyses' growth held
   by words. Its line: `WASM ESCAPES: N of N cases`. *)

open Wasm_lowering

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

let analysed ?(exports = []) text =
  match Program_module.analysed ~file:"plant.kava" ~exports text with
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
    | Object_lit parts -> List.iter (function Ast.Field { value; _ } | Object_spread (value, _) -> walk_expression value) parts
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

let refusal_of text =
  match Program_module.compiled ~file:"plant.kava" ~exports:[] ~free_body:Listing text with
  | Compiled _ -> "compiled"
  | Kava_refused why -> "kava refused: " ^ why
  | Lowering_refused refusal -> refusal.what

let page text ~exports =
  let _, facts, e = analysed ~exports text in
  match Lower_exports.page_checked facts e with Ok () -> "kept" | Error r -> r.what

(* ---- Growth: the two analyses' words at 1x and 8x. ---- *)
let words text =
  let read, facts, _ = analysed text in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let e = Escapes.of_program read facts in
  ignore (Liveness.of_program read facts e);
  (Gc.allocated_bytes () -. before) /. float_of_int (Sys.word_size / 8)

let grows name make n =
  let small = words (make n) and large = words (make (8 * n)) in
  let ratio = large /. small in
  Printf.printf "%s: words at 8x / at 1x: %.2f\n" name ratio;
  check (Printf.sprintf "%s grows linearly (words at 8x / at 1x: %.2f; linear 8, quadratic 64, bound 14)" name ratio) (ratio < 14.0)

let repeat n f = String.concat "" (List.init n f)

let call_chain n =
  repeat n (fun i -> Printf.sprintf "function f%d(s: string): string { return f%d(s + \"x\"); }\n" i (i + 1))
  ^ Printf.sprintf "function f%d(s: string): string { return s; }\nconsole.log(f0(\"a\"));\n" n

let ring n =
  repeat n (fun i -> Printf.sprintf "function f%d(s: string, k: number): string { if (k <= 0) return s + \"!\"; return f%d(s + \"x\", k - 1); }\n" i ((i + 1) mod n))
  ^ "console.log(f0(\"a\", 5));\n"

let nested n =
  "function f(): number {\n  let t: number = 0;\n"
  ^ repeat n (fun i -> Printf.sprintf "for (let i%d: number = 0; i%d < 2; i%d++) {\nconst a%d: number[] = [i%d];\nt = t + a%d[0];\n" i i i i i i)
  ^ repeat n (fun _ -> "}\n") ^ "  return t;\n}\nconsole.log(f());\n"

let nested_contents n =
  let shape = "number" ^ String.concat "" (List.init n (fun _ -> "[]")) in
  let literal = String.make n '[' ^ "1" ^ String.make n ']' in
  Printf.sprintf "function g(x: %s): %s { return x; }\nfunction f(): i64 { const a: %s = %s; return g(a).length; }\nconsole.log(f());\n" shape shape shape literal

let linked_chain n =
  repeat n (fun i -> Printf.sprintf "function f%d(a: string[], b: string[]): void { f%d(a, b); }\n" i (i + 1))
  ^ Printf.sprintf "function f%d(a: string[], b: string[]): void { b.push(a[0]); }\nconst G: string[] = [];\nfunction g(t: string): void { f0([t + \"!\"], G); }\ng(\"a\");\nconsole.log(G.length);\n" n

let appends n = "function f(): string {\n  let s: string = \"\";\n" ^ repeat n (fun i -> Printf.sprintf "  s += \"%d\";\n" i) ^ "  return s;\n}\nconsole.log(f());\n"

let () =
  (* Local, and its near miss, returned. *)
  plant "an array used only here is local" "function f(): number { const a: number[] = [1, 2]; return a[0]; }\nconsole.log(f());" ~owner:"f" Array_literal "local";
  plant "near miss: returned" "function f(): number[] { const a: number[] = [1, 2]; return a; }\nconsole.log(f().length);" ~owner:"f" Array_literal "returned";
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
    "function k(s: string): string { return s; }\nfunction f(t: string): i64 { return k(t + \"!\").length; }\nconsole.log(f(\"a\"));" ~owner:"f" Text_joined "kept by k's parameter 0";
  plant "passed to a callee that pushes it onto a global's array: the link puts it in the global"
    "const G: string[] = [];\nfunction keep(xs: string[], s: string): void { xs.push(s); }\nfunction f(t: string): void { keep(G, t + \"!\"); }\nf(\"a\");\nconsole.log(G.length);"
    ~owner:"f" Text_joined "into a global, kept by keep's parameter 0";
  (* A recursive pair, iterated inside its component. *)
  let ring_text keep =
    Printf.sprintf
      "function a(s: string, n: number): %s { if (n <= 0) return %s; return b(s, n - 1); }\nfunction b(s: string, n: number): %s { return a(s, n); }\nfunction f(t: string): i64 { return %s; }\nconsole.log(f(\"x\"));"
      (if keep then "string" else "i64") (if keep then "s" else "s.length") (if keep then "string" else "i64") (if keep then "a(t + \"y\", 3).length" else "a(t + \"y\", 3)")
  in
  plant "a recursive pair that returns its parameter keeps it" (ring_text true) ~owner:"f" Text_joined "kept by a's parameter 0";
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
  (* Liveness: after a loop's site, what the back edge still reads. *)
  let carried = "function f(n: number): number {\n  let prev: number[] = [0];\n  let cur: number[] = [0];\n  for (let i: number = 0; i < n; i++) {\n    prev = cur;\n    cur = [i];\n  }\n  return prev[0] + cur[0];\n}\nconsole.log(f(3));" in
  check_text "after `cur = [i]` in its loop, prev is live (read past the loop) and cur is not (written)" (live_names ~nth:2 carried ~owner:"f" Array_literal) "prev";
  let scratch = "function f(n: number): number {\n  let t: number = 0;\n  for (let i: number = 0; i < n; i++) {\n    const a: number[] = [i];\n    t = t + a[0];\n  }\n  return t;\n}\nconsole.log(f(3));" in
  check_text "near miss: a scratch array's own name, written by it, is not live after it" (live_names scratch ~owner:"f" Array_literal) "";
  let outer = "function f(n: number): i64 {\n  let held: string = \"h\";\n  let t: i64 = 0;\n  for (let i: number = 0; i < n; i++) {\n    t = t + held.length;\n    held = \"g\";\n    for (let j: number = 0; j < 2; j++) {\n      const s: string = \"x\" + j;\n      t = t + s.length;\n    }\n  }\n  return t;\n}\nconsole.log(f(3));" in
  check_text "an inner loop's site sees what the outer loop's next pass reads first" (live_names outer ~owner:"f" Text_joined) "held";
  let outer_written = "function f(n: number): i64 {\n  let held: string = \"h\";\n  let t: i64 = 0;\n  for (let i: number = 0; i < n; i++) {\n    held = \"g\";\n    t = t + held.length;\n    for (let j: number = 0; j < 2; j++) {\n      const s: string = \"x\" + j;\n      t = t + s.length;\n    }\n  }\n  return t;\n}\nconsole.log(f(3));" in
  check_text "near miss: written before it is read on the next pass, it is not live" (live_names outer_written ~owner:"f" Text_joined) "";
  (* The page contract (Lower_exports.page_checked; not yet called by the
     lowering, which waits on the owner's call for corner_page). *)
  check_text "a frame's push onto a `_start` array is refused"
    (page ~exports:[ "draw" ] "const HELD: number[] = [];\nfunction draw(t: number): number { HELD.push(t); return 1; }\nconsole.log(draw(1));")
    "a value made during a page's call and kept where `_start`'s values live (a push growth in `draw`: into a global); the page's heap reset would hand its bytes out again, so make it in `_start`";
  check_text "near miss: a frame's own array is kept"
    (page ~exports:[ "draw" ] "function draw(t: number): number { const xs: number[] = []; xs.push(t); return toNumber(xs.length); }\nconsole.log(draw(1));") "kept";
  check_text "near miss: `_start`'s own push is kept"
    (page ~exports:[ "draw" ] "const HELD: number[] = [];\nHELD.push(1);\nfunction draw(t: number): number { return HELD[0] + t; }\nconsole.log(draw(1));") "kept";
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
    (callee_contents "function first(xs: string[]): string { return xs[0]; }" "first([s]).length") ~owner:"f" Text_joined "kept by first's parameter 0";
  plant "(a) near miss: a callee reading its parameter's item keeps nothing"
    (callee_contents "function first(xs: string[]): i64 { return xs[0].length; }" "first([s])") ~owner:"f" Text_joined "local";
  plant "(b) a callee pushing its parameter's item into another parameter: the caller's out holds it"
    "function mv(a: string[], b: string[]): void { b.push(a[0]); }\nfunction f(out: string[], t: string): void { const s: string = t + \"!\"; mv([s], out); }\nconst G: string[] = [];\nf(G, \"a\");\nconsole.log(G[0]);"
    ~owner:"f" Text_joined "into the heap, kept by mv's parameter 0";
  plant "(b) near miss: pushing a new string made of it keeps nothing"
    "function mv(a: string[], b: string[]): void { b.push(a[0] + \"?\"); }\nfunction f(out: string[], t: string): void { const s: string = t + \"!\"; mv([s], out); }\nconst G: string[] = [];\nf(G, \"a\");\nconsole.log(G[0]);"
    ~owner:"f" Text_joined "local";
  plant "(c) a callee wrapping its parameter's item in a returned object keeps it"
    ("type B = { k: string };\n" ^ callee_contents "function wrap(xs: string[]): B { return { k: xs[0] }; }" "wrap([s]).k.length") ~owner:"f" Text_joined "kept by wrap's parameter 0";
  plant "(c) near miss: wrapping a constant keeps nothing"
    ("type B = { k: string };\n" ^ callee_contents "function wrap(xs: string[]): B { return { k: \"c\" }; }" "wrap([s]).k.length") ~owner:"f" Text_joined "local";
  plant "(d) a callee writing its parameter's item to a global keeps it there"
    ("let G: string = \"\";\n" ^ callee_contents "function save(xs: string[]): i64 { G = xs[0]; return 0; }" "save([s])") ~owner:"f" Text_joined "into a global, kept by save's parameter 0";
  plant "(d) near miss: writing a new string keeps nothing of it"
    ("let G: string = \"\";\n" ^ callee_contents "function save(xs: string[]): i64 { G = xs[0] + \"?\"; return 0; }" "save([s])") ~owner:"f" Text_joined "local";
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
  plant "a value a callee links into another argument reaches a global through it" (via true) ~owner:"f" Object_literal "into a global, kept by put's parameter 0";
  plant "near miss: the other argument's items never reach a global" (via false) ~owner:"f" Object_literal "kept by put's parameter 0";
  plant "the linked value's own contents reach the global too" (via true) ~owner:"f" Text_joined "into a global, kept by put's parameter 0";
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
  (* Growth. *)
  grows "a call chain" call_chain 40;
  grows "a recursive ring" ring 40;
  grows "nested loops" nested 6;
  grows "`s +=` sites" appends 100;
  grows "nested contents" nested_contents 6;
  grows "linked parameters down a call chain" linked_chain 40;
  Printf.printf "WASM ESCAPES: %d of %d cases\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
