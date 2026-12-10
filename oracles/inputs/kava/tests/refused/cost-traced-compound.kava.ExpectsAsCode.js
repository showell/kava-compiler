// refused: cost: the loop at line 6 walks `m`, and `m` is written by `+=` at line 4, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 6, column 3)
function work(xs       , ys       )                             {
  let m      = ys.length;
  m += 5;
  let c      = xs.length;
  for (let i      = 0; i < m; i++) c++;
  return c;
}

              
                                                                                          
 
