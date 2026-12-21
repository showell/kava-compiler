// refused: type: `a | 0` takes i32s, and its operands are number: JavaScript would cut their bits to 32: convert them, `to_i32(...)` (line 3, column 15)
const a         = 1.5;
print_line(`${a | 0}`);
