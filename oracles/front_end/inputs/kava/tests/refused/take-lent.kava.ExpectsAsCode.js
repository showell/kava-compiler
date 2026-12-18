// refused: `m` is lent, and `take` would change it: lend it for change instead (`inout m`) (line 3, column 10)
function peek(     m) {
  return m.take("a");
}
print_line(`${peek(new Map())}`);
