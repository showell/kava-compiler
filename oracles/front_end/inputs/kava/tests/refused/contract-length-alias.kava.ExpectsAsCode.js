function positive(n: i32): i32 requires n >= 1 {
  return n;
}
function main(xs: i32[]): void {
  const ys: i32[] = xs;
  if (xs.length >= 1) {
    ys.pop();
    print_line(`${positive(to_i32(xs.length))}`);
  }
}
main([1]);
