// refused: cost: the loop at line 5 walks `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost logarithmic(xs.length + ys.length)` (line 5, column 3)
function main(xs       , ys       )                                  {
  let lo      = 0;
  let hi      = ys.length;
  while (lo < hi) {
    const mid = div_trunc(lo + hi, 2);
    if (mid < 0) hi = mid - 1; else lo = mid + 1;
  }
  return lo;
}

              
                                                       
 
