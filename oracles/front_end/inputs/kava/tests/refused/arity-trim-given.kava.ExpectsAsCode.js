// refused: arity: `a string's trim` takes no arguments, and is given 1: call it with none (line 4, column 21)
// A builtin of no parameters says so, and to call it with none.
const s         = " a ";
print_line(`${s.trim(" ")}`);
