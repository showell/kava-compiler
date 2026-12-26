function positive(x: i32): i32 ensures result > 0 {
  if (x < 0) return -x;
  return x;
}
print_line(`${positive(3)}`);
