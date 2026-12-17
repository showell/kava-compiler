(* The growth checks' programs, by size: test/test_wasm_escapes.ml holds
   their words, test/growth_counted.ml runs them for
   scripts/compiler_growth.shale, which holds their instructions. *)

let repeat n f = String.concat "" (List.init n f)

let call_chain n =
  repeat n (fun i -> Printf.sprintf "function f%d(s: string): string { return f%d(s + \"x\"); }\n" i (i + 1))
  ^ Printf.sprintf "function f%d(s: string): string { return s; }\nconsole.log(f0(\"a\"));\n" n

let loop_chain n =
  repeat n (fun i ->
      Printf.sprintf "function f%d(k: i32): number {\n  let t: number = 0;\n  for (let i: i32 = 0; i < k; i++) {\n    const a: number[] = [1];\n    t = t + a[0] + f%d(k - 1);\n  }\n  return t;\n}\n" i (i + 1))
  ^ Printf.sprintf "function f%d(k: i32): number { return 1; }\nconsole.log(f0(2));\n" n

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

let linked_ring n =
  repeat n (fun i -> Printf.sprintf "function f%d(a: string[], b: string[], k: number): void { if (k <= 0) { b.push(a[0]); return; } f%d(b, a, k - 1); }\n" i ((i + 1) mod n))
  ^ "function g(t: string): i64 { const out: string[] = []; f0([t + \"!\"], out, 5); return out.length; }\nconsole.log(g(\"a\"));\n"

(* The third review's wide shared record: n fields, read by h, passed by
   n functions g0.. to h. *)
let wide n =
  let fields = String.concat ", " (List.init n (fun i -> Printf.sprintf "f%d: string" i)) in
  let reads = String.concat "" (List.init n (fun i -> Printf.sprintf "  t = t + toNumber(r.f%d.length);\n" i)) in
  Printf.sprintf "type R = { %s };\nfunction h(r: R): number {\n  let t: number = 0;\n%s  return t;\n}\n%sconst o: R = { %s };\nlet u: number = 0;\n%sconsole.log(u);\n"
    fields reads
    (repeat n (fun i -> Printf.sprintf "function g%d(r: R): number { return h(r); }\n" i))
    (String.concat ", " (List.init n (fun i -> Printf.sprintf "f%d: \"a\"" i)))
    (repeat n (fun i -> Printf.sprintf "u = u + g%d(o);\n" i))

(* A callee of n `string[]` parameters, each pushed onto once, its
   caller's lengths summed back in one chain of n `+`s: Node_kinds asked
   each `+`'s left operand three times, 3^n in all (14 took 6 s). *)
let many_params n =
  let each f = List.init n f in
  Printf.sprintf "function h(i: i32, %s): void {\n%s}\nfunction f(n: i32): i32 {\n  let t: i32 = 0;\n  for (let i: i32 = 0; i < n; i++) {\n%s    h(i, %s);\n    t = t + %s;\n  }\n  return t;\n}\nconsole.log(f(5));\n"
    (String.concat ", " (each (Printf.sprintf "a%d: string[]")))
    (String.concat "" (each (fun j -> Printf.sprintf "  a%d.push(\"x\" + i);\n" j)))
    (String.concat "" (each (fun j -> Printf.sprintf "    const a%d: string[] = [];\n" j)))
    (String.concat ", " (each (Printf.sprintf "a%d")))
    (String.concat " + " (each (Printf.sprintf "toI32(a%d.length)")))

(* Integers alone, which the x86 lowering compiles too: a chain of n
   functions, each calling the next. *)
let integer_chain n =
  repeat n (fun i -> Printf.sprintf "function f%d(k: i64): i64 { return f%d(k + 1) - 1; }\n" i (i + 1))
  ^ Printf.sprintf "function f%d(k: i64): i64 { return k; }\nconsole.log(f0(2));\n" n

(* One function of n statements, integers alone, a branch at each. *)
let integer_body n =
  "function f(k: i64): i64 {\n  let t: i64 = 0;\n"
  ^ repeat n (fun i -> Printf.sprintf "  if (t > %d) { t = t - k; } else { t = t + %d; }\n" i i)
  ^ "  return t;\n}\nconsole.log(f(3));\n"

(* One loop calling each of n recursive functions (which stay calls), in
   a wide body: the inliner's planner keeps the calls a body still makes
   at a hot site, n of them here (Inlining.decided). *)
let wide_calls n =
  repeat n (fun i -> Printf.sprintf "function r%d(k: i64): i64 { if (k <= 0) { return 0; } return r%d(k - 1) + 1; }\n" i i)
  ^ "function f(k: i64): i64 {\n  let t: i64 = 0;\n  for (let i: i64 = 0; i < k; i++) {\n"
  ^ repeat n (fun i -> Printf.sprintf "    t = t + r%d(i);\n" i)
  ^ "  }\n  return t;\n}\nconsole.log(f(3));\n"

let appends n ="function f(): string {\n  let s: string = \"\";\n" ^ repeat n (fun i -> Printf.sprintf "  s += \"%d\";\n" i) ^ "  return s;\n}\nconsole.log(f());\n"
