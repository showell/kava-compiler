// refused: cost: the loop at line 5 runs n times, so `last_at_most` can be linear, not the declared logarithmic(xs.length): claim `cost linear(xs.length)`, or bound the loop by a literal, `for (let i = 0; i < 3; ++i)`, or halve a gap in it as a binary search does, in a shape LANGUAGE.md 2.11 names (line 5, column 3)
function last_at_most(xs          , x        )                                  {
  let lo      = 0;
  let hi      = to_i32(xs.length - 1);
  while (lo < hi) {
    const mid      = div_trunc(lo + hi, 2);
    if (xs[mid] <= x) lo = mid;
    else hi = mid - 1;
  }
  return lo;
}

                      
                
                                         
                       
 
