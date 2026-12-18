// refused: type: `any` is TypeScript's, and KavaScript has no such type: write the value's own type, a scalar (`number`, `i64`, `string`, ...), an array, a record or a class (line 2, column 1)
function f(xs     )      {
  return 1;
}
print_line(`${f([1])}`);
