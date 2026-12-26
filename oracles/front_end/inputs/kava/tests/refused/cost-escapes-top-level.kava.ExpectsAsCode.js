let G: i64[] = [];
function stash(a: i64[]): void {
  G = a;
}
function growG(): void {
  G.push(0);
}
function f(xs: i64[]): i64 cost linear(xs.length) {
  const n0 = xs.length;
  stash(xs);
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) growG();
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
