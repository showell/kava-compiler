function main(xs: i64[]): i64                             {
  let lo: i64 = 0;
  let hi: i64 = xs.length;
  const end: i64 = xs.length;
  while (lo < hi) {
    const mid = div_trunc(lo + hi, 2);
    if (squeeze()) hi = mid - 1; else lo = mid + 1;
  }
  function squeeze(): boolean {
    const m: i64 = div_trunc(lo + hi, 2);
    hi = math_min(m + 3, end);
    return false;
  }
  return lo;
}

              
                    
 
