function q(x: i64): i64                 {
  return x % 4;
}
function h(a = q(-7)) {
  return a;
}
print_line(`${h()}`);
