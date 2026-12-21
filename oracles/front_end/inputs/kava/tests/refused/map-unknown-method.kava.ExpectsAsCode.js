// refused: type: `m.for_each(a function)`: `for_each` on a Map<string, i32>, with these arguments, isn't among the methods the type rules know: use `get`, `take`, `set`, `has` or `delete`, or walk `m.keys()` or `m.values()` with `for...of` (line 4, column 11)
// A Map's methods the type rules don't know are refused, naming those they do.
const m                   = new Map();
m.for_each((v, k) => print_line(`${k} ${v}`));
