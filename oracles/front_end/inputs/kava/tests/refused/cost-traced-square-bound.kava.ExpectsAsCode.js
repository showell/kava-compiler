// refused: cost: the loop at line 5 walks `m`, and `m` is given a value at line 3 whose size kava can't trace, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 5, column 3)
function f(xs       , ys       )                             {
  const m = xs.length * xs.length;
  let c      = 0;
  for (let i      = 0; i < m; ++i) ++c;
  return c;
}
           
                                                                                          
 
print_line(`${f([1], [2])}`);
