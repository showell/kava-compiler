function triples(xs       )                                {
  let count      = 0;
  for (const x of xs) {
    for (const y of xs) {
      if (xs.includes(x + y)) ++count;
    }
  }
  return count;
}

                 
                    
 
