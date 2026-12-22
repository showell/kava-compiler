function helper(t) { return main([1], [2]); }
function main(xs       , ys       )                                         {
  let c      = 0;
  for (let i      = 0; i < xs.length; ++i) ++c;
  const next = [0];
  if (ys.length > 0) next.for_each(helper);
  return c;
}

              
                              
 
print_line(`${main([1, 2, 3], [])}`);
