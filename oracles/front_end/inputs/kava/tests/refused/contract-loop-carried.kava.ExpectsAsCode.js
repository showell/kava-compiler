function digit(n: i32): i32                 {
  return n;
}
function digits(k: i32): i32 {
  let i: i32 = 0;
  while (i < k) {
    digit(i);
    ++i;
  }
  return i;
}
print_line(`${digits(5)}`);
