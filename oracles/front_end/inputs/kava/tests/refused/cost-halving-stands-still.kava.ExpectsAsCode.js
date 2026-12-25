function last_at_most(xs: number[], x: number): i32                             {
  let lo: i32 = 0;
  let hi: i32 = to_i32(xs.length - 1);
  while (lo < hi) {
    const mid: i32 = div_trunc(lo + hi, 2);
    if (xs[mid] <= x) lo = mid;
    else hi = mid - 1;
  }
  return lo;
}

                      
                
                                         
                       
 
