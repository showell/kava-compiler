// refused: arity: `parseInt` takes exactly 2 arguments, and is given 1: pass the text and its radix, `parseInt(s, 10)` (line 4, column 23)
// `parseInt` takes its radix, always: `parseInt(s, 10)`.
const s         = "42";
print_line(`${parseInt(s)}`);
