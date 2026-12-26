function byte(b: i32): i32 requires 0 <= b && b <= 255 {
  return b;
}
function low(d: i32): i32 {
  return byte(d & -1);
}
print_line(`${low(7)}`);
