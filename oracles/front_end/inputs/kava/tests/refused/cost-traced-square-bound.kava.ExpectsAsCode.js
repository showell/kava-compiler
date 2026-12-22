function f(xs       , ys       )                             {
  const m = xs.length * xs.length;
  let c      = 0;
  for (let i      = 0; i < m; ++i) ++c;
  return c;
}
           
                              
 
print_line(`${f([1], [2])}`);
