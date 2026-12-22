function g()      {
  const s           = new Set();
  s.add(1);
  s.for_each((v, w, set) => {
    set.add("x");
  });
  return s.size;
}
print_line(`${g()}`);
