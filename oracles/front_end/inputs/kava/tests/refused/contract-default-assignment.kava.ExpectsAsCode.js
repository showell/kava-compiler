function q(x: i64): i64                 {
  return x % 4;
}
let a = 0;
[a = q(-7)] = [];
print_line(`${a}`);
