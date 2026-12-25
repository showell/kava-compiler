type Holder = { a: i32[] };
function positive(n: i32): i32                 {
  return n;
}
function drop(h: Holder): void {
  h.a.pop();
}
function main(xs: i32[]): void {
  const holder: Holder = { a: xs };
  if (xs.length >= 1) {
    drop(holder);
    print_line(`${positive(to_i32(xs.length))}`);
  }
}
main([1]);
