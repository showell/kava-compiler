function main(from     , to     , ys       )                                                              {
  let t      = 0;
  for (const to of [ys.length]) {
    for (let i = from; i < to; ++i) ++t;
  }
  return t;
}

              
                          
 
