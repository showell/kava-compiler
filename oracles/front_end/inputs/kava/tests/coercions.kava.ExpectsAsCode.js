// Each implicit conversion typed code may make, one a line: the near
// misses of kava/tests/refused/type-coerce-*.kava (KavaCoercions.roc).
function f(a        , b     , s        , xs          , words          , r               )       {
  print_line(`${"n=" + a + " b=" + b + " ok=" + true}`);
  print_line(`slot ${a} ${s}`);
  print_line(`${a < 2} ${s < "z"}`);
  print_line(`${a + to_number(b) - 1} ${-a} ${+a}`);
  print_line(`${String(a)} ${Number(s)}`);
  print_line(`${Math.floor(a + 0.5)}`);
  print_line(`${s.includes("b")} ${s.index_of("c")}`);
  print_untyped(xs[b], r["a"]);
  print_line(`${xs.join(",")} ${words.slice(0, words.length).sort((p, q) => (p < q ? -1 : p > q ? 1 : 0)).join(",")}`);
  print_line(xs.slice(0, xs.length).sort((p, q) => p - q).join(","));
}
f(1, 1, "abc", [10, 9, 1], ["b", "a"], { a: 4 });
function print_untyped(...values) {
  print_line(values.join(" "));
}
