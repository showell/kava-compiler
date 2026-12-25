function f(xs: i64[]): void {
  arguments[0][3] = 1;
}
function g(): i64 {
  const xs: i64[] = [];
  f(xs);
  return xs.length;
}
print_line(`${g()}`);
