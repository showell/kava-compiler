function gap(a: i32, b: i32): i32 ensures 0 <= result {
  return b - a;
}
print_line(`${gap(3, 7)}`);
