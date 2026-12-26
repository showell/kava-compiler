function setlen(a: { length: i64 }, k: i64): i64 { a.length = k; return 0; }
function main(xs: i64[], k: i64, rs: { length: i64 }): i64 cost linear(xs.length) {
  setlen(rs, k);
  let c: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) ++c;
  return c;
}

              
                                      
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
