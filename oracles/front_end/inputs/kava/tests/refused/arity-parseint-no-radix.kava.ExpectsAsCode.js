// refused: arity: `parse_int` takes exactly 2 arguments, and is given 1: pass the text and its radix, `parse_int(s, 10)` (line 4, column 24)
// `parseInt` takes its radix, always: `parseInt(s, 10)`.
const s         = "42";
print_line(`${parse_int(s)}`);
