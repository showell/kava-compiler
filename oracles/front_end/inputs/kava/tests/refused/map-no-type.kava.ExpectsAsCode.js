// refused: type: `m` has no known type (`new Map()` is a Map made with no declared type), and `made`'s result is Map<string, i32>: declare it with its type where it is made: `const m: Map<string, i32> = new Map()` (line 5, column 10)
// `new Map()` has a type only where a typed place gives it one.
function made()                   {
  const m = new Map();
  return m;
}
print_line(`${made().size}`);
