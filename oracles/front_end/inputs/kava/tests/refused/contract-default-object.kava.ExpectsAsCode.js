function q(x     )                      {
  return x % 4;
}
const { a = q(-7) } = {};
print_line(`${a}`);
