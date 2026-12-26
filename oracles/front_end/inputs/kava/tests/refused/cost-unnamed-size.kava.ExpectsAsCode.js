function pairs(xs: i64[], ys: i64[]): i64 cost quadratic(xs.length) {
  let count: i64 = 0;
  for (const x of xs) {
    for (const y of ys) {
      if (x < y) ++count;
    }
  }
  return count;
}

               
                              
 
