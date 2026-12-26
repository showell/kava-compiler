function f(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  const zs = xs.length > 0 ? ys : xs;
  let s: i64 = 0;
  for (const z of zs) s += z;
  return s;
}
           
                              
 
print_line(`${f([1], [2])}`);
