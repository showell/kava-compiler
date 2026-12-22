function g()      {
  const r             = { a: 0 };
  [r.a] = ["s"];
  const v      = r.a;
  return v;
}
print_line(`${g()}`);
