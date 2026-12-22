function pairs(xs       )                             {
  let count      = 0;
  for (const x of xs) {
    for (const y of xs) {
      if (x < y) ++count;
    }
  }
  return count;
}

               
                    
 
