// refused: arity: `Math.max` takes exactly 2 arguments, and is given 3: compare two at a time, `Math.max(a, Math.max(b, c))` (line 7, column 23)
// `Math.max` takes exactly two numbers; three nest, as
// arity-replacements.kava does.
const a      = 1;
const b      = 3;
const c      = 2;
print_line(`${Math.max(a, b, c)}`);
