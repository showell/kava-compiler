function seenBefore(xs: i64[], i: i64): boolean {
  return xs.index_of(xs[i]) < i;
}

function uniqueCount(xs: i64[]): i64 cost linear(xs.length) {
  let count: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    if (!seenBefore(xs, i)) ++count;
  }
  return count;
}

                     
                    
 
