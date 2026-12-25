function f(xs: i64[], ys: i64[]): i64                           {
  let n: i64 = 0;
  for (const x of xs) {
    for (const y of xs) ++n;
  }
  let s: i64 = 0;
  for (const x of xs) {
    for (let i: i64 = 0; i < n; ++i) s += 1;
  }
  return s;
}
           
                              
 
print_line(`${f([1], [2])}`);
