function g()      {
  const m                     = new Map();
  m.set("a", []);
  const a = m?.get("a");
  a[3] = 1;
  return 0;
}
print_line(`${g()}`);
