// refused: type: `c` is a built-in's index or count, an i32 or an i64, but it is a number, which may hold a fraction: convert it, `to_i64(...)` (line 4, column 25)
const t = "abc";
const c         = 1.5;
print_line(`${t.char_at(c)}`);
