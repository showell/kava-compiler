function g(): i64 {
  const m: Map<string, i64[]> = new Map();
  m.set("a", []);
  m.get("a")[3] = 1;
  const v: i64 = m.get("a")[0];
  return v;
}
print_line(`${g()}`);
