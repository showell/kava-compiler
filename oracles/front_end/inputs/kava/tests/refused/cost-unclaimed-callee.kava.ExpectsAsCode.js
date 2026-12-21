// refused: cost: the loop at line 8 runs n times and calls `seenBefore` at line 9, which has no cost claim and isn't constant (`xs.index_of` at line 3 costs linear(xs.length)): give `seenBefore` a cost claim (line 9, column 10)
function seenBefore(xs       , i     )          {
  return xs.index_of(xs[i]) < i;
}

function uniqueCount(xs       )                             {
  let count      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    if (!seenBefore(xs, i)) ++count;
  }
  return count;
}

                     
                                                  
 
