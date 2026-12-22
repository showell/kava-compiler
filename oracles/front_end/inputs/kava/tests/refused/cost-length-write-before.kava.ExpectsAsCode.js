function main(xs       , k     , rs                 )                             {
  rs.length = k;
  let c      = 0;
  for (let i      = 0; i < xs.length; ++i) ++c;
  return c;
}

              
                                      
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
