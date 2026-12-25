function f(xs: i64[]): i64                        {
  const n0 = xs.length;
  const o: { a: i64[] } = { a: xs };
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) o.a.push(0);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
