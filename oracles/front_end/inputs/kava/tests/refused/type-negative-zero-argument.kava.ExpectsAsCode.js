// refused: type: an i32 has no -0: write `0` (line 6, column 17)
// An integer holds no -0 (kava/LANGUAGE.md, "No -0"): an argument's.
function f(a     )      {
  return a;
}
print_line(`${f(-0)}`);
