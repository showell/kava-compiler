function main(xs: i64[]): i64                             {
  let lo: i64 = 0;
  let hi: i64 = to_i64(math_floor(math_sqrt(to_number(xs.length))));
  while (lo < hi) {
    const mid = div_trunc(lo + hi, 2);
    if (mid < 0) hi = mid - 1; else lo = mid + 1;
  }
  return lo;
}

              
                    
 
