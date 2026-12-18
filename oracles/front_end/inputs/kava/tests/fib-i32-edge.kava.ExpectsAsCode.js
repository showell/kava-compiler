// i32 at its edge: F(46) = 1836311903 fits; F(47) = 2971215073 is past
// 2^31 - 1, so checked mode traps its `+` with `i32 overflow`. The loop
// computes F(n) last, never F(n + 1).
function fib(n     )      {
  if (n < 1) {
    return 0;
  }
  let a      = 0;
  let b      = 1;
  for (let i      = 1; i < n; i++) {
    const next      = a + b;
    a = b;
    b = next;
  }
  return b;
}
print_line(`${fib(46)}`);
print_line(`${fib(47)}`);
