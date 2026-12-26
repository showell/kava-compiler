function f(xs: i64[]): i64 cost linear(xs.length) {
  const n0 = xs.length;
  const big: i64[] = [];
  let s: i64 = 0; let zs = [];
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    big.push(0);
    big.push(0);
    if (i + 1 === xs.length && big.length < n0 * n0) [...zs] = big;
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
