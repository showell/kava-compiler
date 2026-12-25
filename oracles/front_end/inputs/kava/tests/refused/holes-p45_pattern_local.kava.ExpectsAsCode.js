function g(): i64 {
  let a: i64 = 0;
  [a] = ["s"];
  return a;
}
print_line(`${g()}`);
