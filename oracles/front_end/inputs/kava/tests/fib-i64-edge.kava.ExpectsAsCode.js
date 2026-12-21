// i64 at its edge: kava's i64 is the safe integers, ±(2^53 - 1)
// (LANGUAGE.md). F(78) = 8944394323791464 fits; F(79) = 14472334024676221
// is past 2^53 - 1, so checked mode traps its `+` with `i64 overflow`.
// The loop computes F(n) last, never F(n + 1).
function fib(n     )      {
  if (n < 1) {
    return 0;
  }
  let a      = 0;
  let b      = 1;
  for (let i      = 1; i < n; ++i) {
    const next      = a + b;
    a = b;
    b = next;
  }
  return b;
}
print_line(`${fib(78)}`);
print_line(`${fib(79)}`);
