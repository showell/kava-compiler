function q(x     )                      {
  return x % 4;
}
const h = (a = q(-7)) => a;
print_line(`${h()}`);
