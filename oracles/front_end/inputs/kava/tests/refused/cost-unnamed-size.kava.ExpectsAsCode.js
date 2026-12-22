function pairs(xs       , ys       )                                {
  let count      = 0;
  for (const x of xs) {
    for (const y of ys) {
      if (x < y) ++count;
    }
  }
  return count;
}

               
                              
 
