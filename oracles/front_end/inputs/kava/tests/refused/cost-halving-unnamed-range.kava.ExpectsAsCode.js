function main(xs       , ys       )                                  {
  let lo      = 0;
  let hi      = ys.length;
  while (lo < hi) {
    const mid = div_trunc(lo + hi, 2);
    if (mid < 0) hi = mid - 1; else lo = mid + 1;
  }
  return lo;
}

              
                         
 
