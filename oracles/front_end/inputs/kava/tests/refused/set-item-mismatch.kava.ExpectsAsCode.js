// refused: type: `"x"` is string, and the Set<i64>'s item is i64: type the Set<i64>'s item as `string` (line 4, column 6)
// A Set's item is held to its type at every `add`.
const s           = new Set();
s.add("x");
print_line(`${s.size}`);
