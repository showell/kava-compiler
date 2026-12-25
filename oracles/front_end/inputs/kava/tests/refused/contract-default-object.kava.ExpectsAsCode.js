function q(x: i64): i64                 {
  return x % 4;
}
const { a = q(-7) } = {};
print_line(`${a}`);
