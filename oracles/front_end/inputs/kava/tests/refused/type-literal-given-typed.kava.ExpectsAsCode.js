// refused: type: `total` starts as an integer literal, which gives it no type, and `total += i` gives it an i32: type `total` where it is declared: `let total: i32 = ...` (line 7, column 37)
// A local that starts as an integer literal has no type, so a typed
// number written to it would lose its proof (here, the i32 overflow trap):
// it is refused, naming the annotation, `let total: i32 = 0` (typed.kava).
function sumTo(n     )      {
  let total = 0;
  for (let i      = 1; i <= n; i++) total += i;
  return total;
}

print_line(`${sumTo(3)}`);
