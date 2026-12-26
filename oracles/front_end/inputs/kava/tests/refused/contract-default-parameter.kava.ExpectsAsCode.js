function q(x: i64): i64 requires 0 <= x {
  return x % 4;
}
function h(a = q(-7)) {
  return a;
}
print_line(`${h()}`);
