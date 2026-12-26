function q(x: i64): i64 requires 0 <= x {
  return x % 4;
}
const { a = q(-7) } = {};
print_line(`${a}`);
