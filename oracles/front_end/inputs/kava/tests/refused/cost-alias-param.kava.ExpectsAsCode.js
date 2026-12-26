function work(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  const zs = ys;
  let count: i64 = xs.length;
  for (const z of zs) ++count;
  return count;
}

              
                              
 
