// refused: type: `v` and `i` are arithmetic's operands, but `v` and `i` have no proved type: annotate where each comes from with its type (line 5, column 21)
function g()      {
  const xs        = [1];
  xs.for_each(((v, i) => {
    print_line(`${v + i}`);
  }));
  return xs.length;
}
print_line(`${g()}`);
