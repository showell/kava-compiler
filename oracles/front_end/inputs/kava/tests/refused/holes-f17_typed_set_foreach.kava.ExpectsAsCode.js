// refused: type: `s.for_each(a function)`: `for_each` on a Set<i64>, with these arguments, isn't among the methods the type rules know: use `add`, `has` or `delete`, or walk it with `for...of` (line 5, column 13)
function g()      {
  const s           = new Set();
  s.add(1);
  s.for_each((v, w, set) => {
    set.add("x");
  });
  return s.size;
}
print_line(`${g()}`);
