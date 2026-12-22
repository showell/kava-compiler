function main(xs       , k     , rs                 )                             {
  let c      = 0;
  rs.length = xs.length * xs.length;
  for (const x of xs) ++c;
  return c;
}

              
                                      
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
