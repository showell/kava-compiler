function main(from: i32, to: i32, ys: i32[]): i32                                                         {
  let t: i32 = 0;
  for (const to of [ys.length]) {
    for (let i = from; i < to; ++i) ++t;
  }
  return t;
}

              
                          
 
