// refused: type: `m.forEach(a function)`: `forEach` on a Map<string, i64[]>, with these arguments, isn't among the methods the type rules know: use `get`, `take`, `set`, `has` or `delete`, or walk `m.keys()` or `m.values()` with `for...of` (line 5, column 12)
function g()      {
  const m                     = new Map();
  m.set("a", []);
  m.forEach((v, k) => {
    v.length = 9;
  });
  return 0;
}
print_line(`${g()}`);
