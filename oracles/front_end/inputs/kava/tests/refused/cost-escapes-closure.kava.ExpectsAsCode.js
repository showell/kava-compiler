function f(xs: i64[]): i64 cost linear(xs.length) {
  const n0 = xs.length;
  let keep: i64[] = [];
  stash(xs);
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) grow();
  }
  return s;
  function stash(a: i64[]): void {
    keep = a;
  }
  function grow(): void {
    keep.push(0);
  }
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
