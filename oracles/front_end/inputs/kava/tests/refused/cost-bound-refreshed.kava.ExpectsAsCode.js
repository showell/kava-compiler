function f(xs: i64[]): i64                        {
  const n0 = xs.length;
  let m = xs.length;
  let s: i64 = 0;
  for (let i: i64 = 0; i < m; ++i) {
    s += 1;
    if (xs.length < n0 * n0) {
      xs.push(0);
      m = xs.length;
    }
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
