function q(x: i64): i64 requires 0 <= x {
  return x % 4;
}
const h = (a = q(-7)) => a;
print_line(`${h()}`);
