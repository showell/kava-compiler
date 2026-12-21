// refused: type: `c` is a built-in's index or count, an i32 or an i64, but it is a number, which may hold a fraction: convert it, `to_i64(...)` (line 4, column 24)
const xs        = [1, 2, 3];
const c         = 0.5;
print_line(`${xs.slice(c, 2)}`);
