// refused: cost: the loop at line 6 walks `k`, and `k` is given a value at line 4 whose size kava can't trace, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 6, column 3)
function main(xs       , ys       )                             {
  const box        = [ys.length];
  const k = box[0];
  let c      = 0;
  for (let i      = 0; i < k; i++) c++;
  return c;
}

              
                                                       
 
