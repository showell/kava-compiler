// refused: arity: `an array's sort` takes exactly 1 argument, and is given 0: kava's sort wants a comparator, written at the call (line 4, column 23)
function f(n        )       {
  const g = [10, n, "1"];
  print_line(`${g.sort()}`);
}
f(9);
