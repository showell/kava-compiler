// refused: arity: `an array's sort` takes exactly 1 argument, and is given 0: kava's sort wants a comparator, written at the call (line 3, column 37)
function f(xs          )           {
  return xs.slice(0, xs.length).sort();
}
print_line(`${f([10, 9, 1])}`);
