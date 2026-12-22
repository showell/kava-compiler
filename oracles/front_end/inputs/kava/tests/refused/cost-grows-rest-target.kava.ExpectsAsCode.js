function f(xs       )                             {
  const n0 = xs.length;
  const big        = [];
  let s      = 0; let zs = [];
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    big.push(0);
    big.push(0);
    if (i + 1 === xs.length && big.length < n0 * n0) [...zs] = big;
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
