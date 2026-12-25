function byte(b: i32): i32                             {
  return b;
}
function low(d: i32): i32 {
  return byte(d & -1);
}
print_line(`${low(7)}`);
