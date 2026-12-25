function q(x: i64): i64                 {
  return x % 4;
}
for (const [a = q(-7)] of [[]]) {
  print_line(`${a}`);
}
