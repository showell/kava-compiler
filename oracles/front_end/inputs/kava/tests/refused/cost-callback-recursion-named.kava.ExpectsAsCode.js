// refused: cost: `helper` at line 7, which calls itself, has no cost the check can bound: a recursive function's cost isn't enforced yet, so write `helper` with a loop (line 7, column 35)
function helper(t) { return main([1], [2]); }
function main(xs       , ys       )                                         {
  let c      = 0;
  for (let i      = 0; i < xs.length; ++i) ++c;
  const next = [0];
  if (ys.length > 0) next.for_each(helper);
  return c;
}

              
                                                                                          
 
print_line(`${main([1, 2, 3], [])}`);
