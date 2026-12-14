// refused: cost: the loop at line 5 walks `to`, and `to` holds `ys` (line 4), which the claim's size `to - from` doesn't name, so nothing bounds it by n: claim `cost linear(to - from + ys.length)` (line 5, column 5)
function main(from     , to     , ys       )                                                              {
  let t      = 0;
  for (const to of [ys.length]) {
    for (let i = from; i < to; i++) t++;
  }
  return t;
}

              
                                                        
 
