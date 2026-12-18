// refused: cost: the spread `...` at line 3 walks `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 3, column 21)
function main(xs       , ys       )                             {
  const c        = [...ys];
  return c.length + xs.length;
}

              
                                                                                          
 
print_line(`${main([1, 2, 3], [4])}`);
