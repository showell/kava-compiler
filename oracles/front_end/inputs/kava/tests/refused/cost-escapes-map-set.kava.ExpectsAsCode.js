function f(xs: i64[]): i64                        {
  const n0 = xs.length;
  const m: Map<i64, i64[]> = new Map();
  m.set(0, xs);
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) m.get(0).push(0);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
