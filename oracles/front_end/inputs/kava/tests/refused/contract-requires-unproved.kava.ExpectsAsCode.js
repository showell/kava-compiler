function half(n: i32): i32                 {
  return n;
}
function twice(n: i32): i32 {
  return half(n) + half(n);
}
print_line(`${twice(4)}`);
