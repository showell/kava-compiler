function main(xs       , k     , rs                 )                             {
  const zs = rs;
  zs.length = k;
  let c      = 0;
  for (const x of xs) ++c;
  return c;
}

              
                                      
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
