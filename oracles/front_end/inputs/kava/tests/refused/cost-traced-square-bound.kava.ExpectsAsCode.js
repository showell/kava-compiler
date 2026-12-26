function f(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  const m = xs.length * xs.length;
  let c: i64 = 0;
  for (let i: i64 = 0; i < m; ++i) ++c;
  return c;
}
           
                              
 
print_line(`${f([1], [2])}`);
