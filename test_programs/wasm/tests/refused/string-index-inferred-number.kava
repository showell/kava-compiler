// refused: not compiled yet: `t.char_at(c)` reads at `c`, which is number, no integer: an index is a whole number, and a read outside the string or array traps: type the index `i32` where it is declared, or convert it: `to_i32(...)` (line 4, column 24)
const t = "abc";
const c = 1.5;
print_line(`${t.char_at(c)} ${t.code_point_at(c)}`);
