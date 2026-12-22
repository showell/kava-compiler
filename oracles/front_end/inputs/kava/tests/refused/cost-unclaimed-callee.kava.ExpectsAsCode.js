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

                     
                    
 
