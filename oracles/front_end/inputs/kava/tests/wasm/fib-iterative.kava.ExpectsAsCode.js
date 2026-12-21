// The Fibonacci numbers by a loop, past where doubles stay exact.
function fib(n     )         {
  let a         = 0;
  let b         = 1;
  for (let i      = 0; i < n; ++i) {
    const next         = a + b;
    a = b;
    b = next;
  }
  return a;
}
for (let n      = 0; n <= 100; n += 10) {
  print_line(`${n} ${fib(n)}`);
}
print_line(`${fib(1476)} ${fib(1477)}`);
