function triples(xs: i64[]): i64 cost quadratic(xs.length) {
  let count: i64 = 0;
  for (const x of xs) {
    for (const y of xs) {
      if (xs.includes(x + y)) ++count;
    }
  }
  return count;
}

                 
                    
 
