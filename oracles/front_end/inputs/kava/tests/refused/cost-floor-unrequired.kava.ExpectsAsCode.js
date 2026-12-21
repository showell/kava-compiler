// refused: cost: the loop at line 5 counts from `left + 1`, which kava can't prove is at least 0, so it can run more times than its bound: count from what kava proves is at least 0: a number at least 0, an array's or a string's length, a parameter its `requires` bounds below, the counter of a loop counting up from one of these, a `+` of these, a `%` whose left side is one, or a local given one of these once and never written again (line 5, column 3)
function tail(xs       , k     , width     )                             {
  let count      = 0;
  const left      = k % width;
  for (let j      = left + 1; j < xs.length; ++j) ++count;
  return count;
}

              
                                                        
 

print_line(`${tail([1, 2, 3], 0, 3)}`);