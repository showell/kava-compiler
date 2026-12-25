function f(xs: i64[], ys: i64[]): i64                              {
  const big: i64 = 2 ** xs.length;
  let c: i64 = 0;
  for (let w: i64 = 1; w < big; w *= 2) {
    for (let i: i64 = 0; i < xs.length; ++i) ++c;
  }
  return c;
}
           
                              
 
print_line(`${f([1], [2])}`);
