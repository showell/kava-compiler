// F(n) mod m in doubles, at three moduli: a small one, a prime past 2^32
// and 2^52 - 1.
function fib_remainder(n: i32, m: number): number {
  let a: number = 0;
  let b: number = 1;
  for (let i: i32 = 0; i < n; ++i) {
    const sum: number = (a + b) % m;
    a = b;
    b = sum;
  }
  return a;
}
print_line(`${fib_remainder(0, 1000)}`);
print_line(`${fib_remainder(10, 1000)}`);
print_line(`${fib_remainder(1000, 1000000007)}`);
print_line(`${fib_remainder(100000, 4503599627370495)}`);
