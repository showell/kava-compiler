function g()      {
  const r             = { a: 0 };
  ({ b: r.a } = { b: "s" });
  return r.a;
}
print_line(`${g()}`);
