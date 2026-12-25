function grow(p, ...rest) {
  return p;
}
function f(xs: i64[]): i64                        {
  const n0 = xs.length;
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) grow(0, i);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
