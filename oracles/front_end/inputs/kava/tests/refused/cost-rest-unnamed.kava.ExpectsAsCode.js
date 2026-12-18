// refused: cost: the spread `...` at line 5 walks `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 5, column 15)
function main(xs       , ys       )                             {
  let c      = 0;
  for (let i      = 0; i < xs.length; i++) {
    const [a, ...rest] = ys;
    c += 1;
  }
  return c;
}

              
                                                                                          
 
print_line(`${main([1, 2, 3], [4])}`);
