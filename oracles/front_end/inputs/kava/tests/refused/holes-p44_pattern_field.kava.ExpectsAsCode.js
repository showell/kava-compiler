function g(): i64 {
  const r: { a: i64 } = { a: 0 };
  [r.a] = ["s"];
  const v: i64 = r.a;
  return v;
}
print_line(`${g()}`);
