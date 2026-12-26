function pairs(xs: i64[]): i64 cost linear(xs.length) {
  let count: i64 = 0;
  for (const x of xs) {
    for (const y of xs) {
      if (x < y) ++count;
    }
  }
  return count;
}

               
                    
 
