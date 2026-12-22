// A rest parameter holds an array, whatever its type says.
function g(...xs     )      {
  return xs;
}
print_line(`${g(3)}`);
