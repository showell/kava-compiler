function g(): i64 {
  const r: { a: i64 } = { a: 0 };
  ({ b: r.a } = { b: "s" });
  return r.a;
}
print_line(`${g()}`);
