// refused: cost: the loop at line 6 counts from `o.length`, which kava can't prove is at least 0, so it can run more times than its bound: count from what kava proves is at least 0: a number at least 0, an array's or a string's length, a parameter its `requires` bounds below, the counter of a loop counting up from one of these, a `+` of these, a `%` whose left side is one, or a local given one of these once and never written again (line 6, column 3)
// A record's `length` is whatever the record holds, so a loop counting
// up from it may start below 0: a length is an array's or a string's.
function spin(n     , o                 )                     {
  let count      = 0;
  for (let j      = o.length; j < n; ++j) ++count;
  return count;
}

              
                                    
 

print_line(`${spin(3, { length: 0 })}`);
