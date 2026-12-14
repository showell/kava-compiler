// refused: cost: the loop at line 5 walks `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost quadratic(xs.length + ys.length)` (line 5, column 5)
function pairs(xs       , ys       )                                {
  let count      = 0;
  for (const x of xs) {
    for (const y of ys) {
      if (x < y) count++;
    }
  }
  return count;
}

               
                                                                                          
 
