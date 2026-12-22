// refused: arity: `a string's to_string` takes no arguments, and is given 1: a string is its own text, so drop the argument; a number's text in a radix, `n.to_string(16)`, is read in typed code, where `n`'s type says it is a number (line 5, column 26)
// A program with no types holds a known string's `to_string`, which takes
// none (a number's `to_string(16)` is not judged there).
const s = "ff";
print_line(`${s.to_string(16)}`);
