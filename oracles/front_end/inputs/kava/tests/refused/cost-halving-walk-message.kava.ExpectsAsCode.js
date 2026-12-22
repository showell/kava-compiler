// Adversarial pass 14: a binary search's halving loop runs log n times, so
// a linear walk in its `if` makes it linearithmic, and the fault says log n.
function searched(xs          , x        )                                  {
  let lo      = 0;
  let hi      = to_i32(xs.length);
  while (lo < hi) {
    const mid      = div_trunc(lo + hi, 2);
    if (xs.index_of(x) > mid) lo = mid + 1;
    else hi = mid - 1;
  }
  return lo;
}

                  
                
                                         
                       
 
print_line(`${searched([1, 3, 5, 7], 5)}`);
