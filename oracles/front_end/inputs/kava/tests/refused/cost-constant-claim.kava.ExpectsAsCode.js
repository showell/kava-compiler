function firstOf(xs: number[], ys: number[]): number cost constant {
  for (let i: i32 = 0; i < 3; ++i) {
    if (ys.includes(xs[i])) return i;
  }
  return -1;
}

                 
                              
 
