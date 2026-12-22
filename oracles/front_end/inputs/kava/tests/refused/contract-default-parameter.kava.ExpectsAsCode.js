function q(x     )                      {
  return x % 4;
}
function h(a = q(-7)) {
  return a;
}
print_line(`${h()}`);
