// refused: cost: the loop at line 7 runs log n times and `xs.index_of` at line 9 costs linear(xs.length) each time, so the loop can be linearithmic, not the declared logarithmic(xs.length): claim `cost linearithmic(xs.length)`, or take `xs.index_of` out of the loop (line 9, column 12)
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
