function f(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  let n: i64 = 0;
  xs.for_each((x) => { ++n; });
  let s: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) s += 1;
  return s + xs.length;
}
           
                              
 
print_line(`${f([1], [2])}`);
