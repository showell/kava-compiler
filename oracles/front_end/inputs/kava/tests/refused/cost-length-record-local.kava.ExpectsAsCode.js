// refused: cost: the loop at line 7 counts from `start`, which kava can't prove is at least 0, so it can run more times than its bound: count from what kava proves is at least 0: a number at least 0, an array's or a string's length, a parameter its `requires` bounds below, the counter of a loop counting up from one of these, a `+` of these, a `%` whose left side is one, or a local given one of these once and never written again (line 7, column 3)
// A local given a record's `length` is no length either, however it is
// summed: `o.length + 0` is at least 0 only when `o.length` is.
function spin(n     , o                 )                     {
  let count      = 0;
  const start      = o.length + 0;
  for (let j      = start; j < n; j++) count++;
  return count;
}

              
                                    
 

print_line(`${spin(3, { length: 0 })}`);
