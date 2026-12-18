// refused: type: `t += a` has no known type (`a` is a part of a typed value, taken apart), and `t` is i64: a pattern's names have no type: read the part from the typed value itself, a field `<value>.a` or an item `<array>[i]` (line 6, column 27)
// The item stays unknown, an item named with no default is `undefined` past the row's end: a near miss of
// loop-head-default.kava.
function firsts(grid         )      {
  let t      = 0;
  for (const [a] of grid) t += a;
  return t;
}
print_line(`${firsts([[1]])}`);
