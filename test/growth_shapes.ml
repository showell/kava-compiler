let repeat n f = String.concat "" (List.init n f)

let call_chain n =
  repeat n (fun i -> Printf.sprintf "function f%d(s: string): string { return f%d(s + \"x\"); }\n" i (i + 1))
  ^ Printf.sprintf "function f%d(s: string): string { return s; }\nprint_line(`${f0(\"a\")}`);\n" n

let loop_chain n =
  repeat n (fun i ->
      Printf.sprintf "function f%d(k: i32): number {\n  let t: number = 0;\n  for (let i: i32 = 0; i < k; ++i) {\n    const a: number[] = [1];\n    t = t + a[0] + f%d(k - 1);\n  }\n  return t;\n}\n" i (i + 1))
  ^ Printf.sprintf "function f%d(k: i32): number { return 1; }\nprint_line(`${f0(2)}`);\n" n

let ring n =
  repeat n (fun i -> Printf.sprintf "function f%d(s: string, k: number): string { if (k <= 0) return s + \"!\"; return f%d(s + \"x\", k - 1); }\n" i ((i + 1) mod n))
  ^ "print_line(`${f0(\"a\", 5)}`);\n"

let nested n =
  "function f(): number {\n  let t: number = 0;\n"
  ^ repeat n (fun i -> Printf.sprintf "for (let i%d: number = 0; i%d < 2; ++i%d) {\nconst a%d: number[] = [i%d];\nt = t + a%d[0];\n" i i i i i i)
  ^ repeat n (fun _ -> "}\n") ^ "  return t;\n}\nprint_line(`${f()}`);\n"

let nested_contents n =
  let shape = "number" ^ String.concat "" (List.init n (fun _ -> "[]")) in
  let literal = String.make n '[' ^ "1" ^ String.make n ']' in
  Printf.sprintf "function g(x: %s): %s { return x; }\nfunction f(): i64 { const a: %s = %s; return g(a).length; }\nprint_line(`${f()}`);\n" shape shape shape literal

let linked_chain n =
  repeat n (fun i -> Printf.sprintf "function f%d(a: string[], b: string[]): void { f%d(a, b); }\n" i (i + 1))
  ^ Printf.sprintf "function f%d(a: string[], b: string[]): void { b.push(a[0]); }\nconst G: string[] = [];\nfunction g(t: string): void { f0([t + \"!\"], G); }\ng(\"a\");\nprint_line(`${G.length}`);\n" n

let linked_ring n =
  repeat n (fun i -> Printf.sprintf "function f%d(a: string[], b: string[], k: number): void { if (k <= 0) { b.push(a[0]); return; } f%d(b, a, k - 1); }\n" i ((i + 1) mod n))
  ^ "function g(t: string): i64 { const out: string[] = []; f0([t + \"!\"], out, 5); return out.length; }\nprint_line(`${g(\"a\")}`);\n"

let wide n =
  let fields = String.concat ", " (List.init n (fun i -> Printf.sprintf "f%d: string" i)) in
  let reads = String.concat "" (List.init n (fun i -> Printf.sprintf "  t = t + to_number(r.f%d.length);\n" i)) in
  Printf.sprintf "type R = { %s };\nfunction h(r: R): number {\n  let t: number = 0;\n%s  return t;\n}\n%sconst o: R = { %s };\nlet u: number = 0;\n%sprint_line(`${u}`);\n"
    fields reads
    (repeat n (fun i -> Printf.sprintf "function g%d(r: R): number { return h(r); }\n" i))
    (String.concat ", " (List.init n (fun i -> Printf.sprintf "f%d: \"a\"" i)))
    (repeat n (fun i -> Printf.sprintf "u = u + g%d(o);\n" i))

let many_params n =
  let each f = List.init n f in
  Printf.sprintf "function h(i: i32, %s): void {\n%s}\nfunction f(n: i32): i32 {\n  let t: i32 = 0;\n  for (let i: i32 = 0; i < n; ++i) {\n%s    h(i, %s);\n    t = t + %s;\n  }\n  return t;\n}\nprint_line(`${f(5)}`);\n"
    (String.concat ", " (each (Printf.sprintf "a%d: string[]")))
    (String.concat "" (each (fun j -> Printf.sprintf "  a%d.push(\"x\" + i);\n" j)))
    (String.concat "" (each (fun j -> Printf.sprintf "    const a%d: string[] = [];\n" j)))
    (String.concat ", " (each (Printf.sprintf "a%d")))
    (String.concat " + " (each (Printf.sprintf "to_i32(a%d.length)")))

let integer_chain n =
  repeat n (fun i -> Printf.sprintf "function f%d(k: i64): i64 { return f%d(k + 1) - 1; }\n" i (i + 1))
  ^ Printf.sprintf "function f%d(k: i64): i64 { return k; }\nprint_line(`${f0(2)}`);\n" n

let integer_body n =
  "function f(k: i64): i64 {\n  let t: i64 = 0;\n"
  ^ repeat n (fun i -> Printf.sprintf "  if (t > %d) { t = t - k; } else { t = t + %d; }\n" i i)
  ^ "  return t;\n}\nprint_line(`${f(3)}`);\n"

let wide_calls n =
  repeat n (fun i -> Printf.sprintf "function r%d(k: i64): i64 { if (k <= 0) { return 0; } return r%d(k - 1) + 1; }\n" i i)
  ^ "function f(k: i64): i64 {\n  let t: i64 = 0;\n  for (let i: i64 = 0; i < k; ++i) {\n"
  ^ repeat n (fun i -> Printf.sprintf "    t = t + r%d(i);\n" i)
  ^ "  }\n  return t;\n}\nprint_line(`${f(3)}`);\n"

let appends n ="function f(): string {\n  let s: string = \"\";\n" ^ repeat n (fun i -> Printf.sprintf "  s += \"%d\";\n" i) ^ "  return s;\n}\nprint_line(`${f()}`);\n"
