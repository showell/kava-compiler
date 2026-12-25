function main(xs: i64[], ys: i64[]): i64                        {
  let c: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    const [a, ...rest] = ys;
    c += 1;
  }
  return c;
}

              
                              
 
print_line(`${main([1, 2, 3], [4])}`);
