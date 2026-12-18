// refused: type: `toI32` is kava's own builtin: a program may not declare it: rename it (line 2, column 10)
function toI32(x) {
  return x;
}
print_line(`${toI32(1)}`);
