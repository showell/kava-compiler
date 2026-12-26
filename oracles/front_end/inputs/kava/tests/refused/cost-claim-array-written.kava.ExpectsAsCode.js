function f(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  xs = ys;
  for (const x of xs) s += x;
  return s;
}
           
                              
 
print_line(`${f([1], [2])}`);
