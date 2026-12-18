// refused: type: `...xs` holds an array of the arguments from its place on, and `i32` is no array's type: type it `i32[]` (line 3, column 1)
// A rest parameter holds an array, whatever its type says.
function g(...xs     )      {
  return xs;
}
print_line(`${g(3)}`);
