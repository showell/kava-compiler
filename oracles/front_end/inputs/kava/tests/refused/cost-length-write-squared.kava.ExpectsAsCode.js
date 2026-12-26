function main(xs: i64[], k: i64, rs: { length: i64 }): i64 cost linear(xs.length) {
  let c: i64 = 0;
  rs.length = xs.length * xs.length;
  for (const x of xs) ++c;
  return c;
}

              
                                      
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
