function g()      {
  const m                     = new Map();
  m.set("a", []);
  m.get("a")[3] = 1;
  const v      = m.get("a")[0];
  return v;
}
print_line(`${g()}`);
