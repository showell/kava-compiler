function main(xs       )                                  {
  let lo      = 0;
  let hi      = xs.length;
  const end      = xs.length;
  while (lo < hi) {
    const mid = div_trunc(lo + hi, 2);
    if (squeeze()) hi = mid - 1; else lo = mid + 1;
  }
  function squeeze()          {
    const m      = div_trunc(lo + hi, 2);
    hi = math_min(m + 3, end);
    return false;
  }
  return lo;
}

              
                    
 
