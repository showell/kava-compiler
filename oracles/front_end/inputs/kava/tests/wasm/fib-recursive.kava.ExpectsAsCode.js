// The Fibonacci numbers by the doubly recursive definition.
function fib(n     )      {
  if (n < 2) return n;
  return fib(n - 1) + fib(n - 2);
}
print_line(`${fib(0)}`);
print_line(`${fib(1)}`);
print_line(`${fib(20)}`);
print_line(`${fib(25)}`);
