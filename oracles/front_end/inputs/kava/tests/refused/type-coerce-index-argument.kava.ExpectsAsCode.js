// refused: type: `ks` is a built-in's index or count, an i32 or an i64, but it is number[]: pass an i32 or an i64 (line 3, column 19)
function f(xs          , ks          )           {
  return xs.slice(ks, xs.length);
}
print_line(`${f([1, 2, 3], [1])}`);
