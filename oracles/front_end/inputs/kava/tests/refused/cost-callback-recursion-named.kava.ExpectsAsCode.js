function helper(t) { return main([1], [2]); }
function main(xs: i64[], ys: i64[]): i64 cost linear(xs.length + ys.length) {
  let c: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) ++c;
  const next = [0];
  if (ys.length > 0) next.for_each(helper);
  return c;
}

              
                              
 
print_line(`${main([1, 2, 3], [])}`);
