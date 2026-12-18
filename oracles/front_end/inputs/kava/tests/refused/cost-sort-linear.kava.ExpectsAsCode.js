// refused: cost: `out.sort` at line 5 costs linearithmic(out.length), so `ranked` can be linearithmic, not the declared linear(xs.length): claim `cost linearithmic(xs.length)`, or take `out.sort` out (line 5, column 7)
// A sort under a linear claim: the static check prices it n log n.
function ranked(xs       )                             {
  const out        = [...xs];
  out.sort((a, b) => a - b);
  let total      = 0;
  for (const x of out) total += x;
  return total;
}

// n numbers, a stride through 0..n-1, so the sort has work to do.
                
                
                                                      
              
 

print_line(`${ranked([3, 1, 2])}`);
