// refused: cost: the loop at line 6 runs n times, so `main` can be linear, not the declared logarithmic(xs.length): claim `cost linear(xs.length)`, or bound the loop by a literal, `for (let i = 0; i < 3; ++i)`, or halve a gap in it as a binary search does, in a shape LANGUAGE.md 2.11 names (line 6, column 3)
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
    hi = Math.min(m + 3, end);
    return false;
  }
  return lo;
}

              
                                                  
 
