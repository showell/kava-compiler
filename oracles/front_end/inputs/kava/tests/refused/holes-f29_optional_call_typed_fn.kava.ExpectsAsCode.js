function put(xs: i64[], k: i64): void {
  xs[k] = 1;
}
function g(): i64 {
  const xs: i64[] = [];
  put?.(xs, "s");
  return xs.length;
}
print_line(`${g()}`);
