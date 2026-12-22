function g()      {
  const m                     = new Map();
  m.set("a", []);
  m.for_each((v, k) => {
    v.length = 9;
  });
  return 0;
}
print_line(`${g()}`);
