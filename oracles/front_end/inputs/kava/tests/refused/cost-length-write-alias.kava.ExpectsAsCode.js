function main(xs: i64[], k: i64, rs: { length: i64 }): i64                        {
  const zs = rs;
  zs.length = k;
  let c: i64 = 0;
  for (const x of xs) ++c;
  return c;
}

              
                                      
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
