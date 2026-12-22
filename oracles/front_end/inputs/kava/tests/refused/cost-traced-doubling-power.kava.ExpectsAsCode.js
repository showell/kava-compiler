function f(xs       , ys       )                                   {
  const big      = 2 ** xs.length;
  let c      = 0;
  for (let w      = 1; w < big; w *= 2) {
    for (let i      = 0; i < xs.length; ++i) ++c;
  }
  return c;
}
           
                              
 
print_line(`${f([1], [2])}`);
