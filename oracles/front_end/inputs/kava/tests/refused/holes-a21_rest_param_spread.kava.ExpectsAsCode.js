// refused: type: a spread can't give `f`'s typed parameters their values: pass each one (line 8, column 12)
function f(...xs       )      {
  return xs.length;
}
function u() {
  const a = [];
  a[2] = 1;
  return f(...a);
}
print_line(`${u()}`);
