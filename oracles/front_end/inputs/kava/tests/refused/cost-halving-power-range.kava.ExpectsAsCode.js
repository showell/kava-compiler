// refused: cost: the loop at line 5 walks `to_i64(math_floor(math_sqrt(to_number(xs.length))))`, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 5, column 3)
function main(xs       )                                  {
  let lo      = 0;
  let hi      = to_i64(math_floor(math_sqrt(to_number(xs.length))));
  while (lo < hi) {
    const mid = div_trunc(lo + hi, 2);
    if (mid < 0) hi = mid - 1; else lo = mid + 1;
  }
  return lo;
}

              
                                                  
 
