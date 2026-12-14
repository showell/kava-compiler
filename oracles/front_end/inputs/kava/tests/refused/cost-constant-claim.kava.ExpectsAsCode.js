// refused: cost: `ys.includes` at line 4 costs linear(ys.length), so `firstOf` can be linear, not the declared constant: claim `cost linear(ys.length)`, or take `ys.includes` out (line 4, column 12)
function firstOf(xs          , ys          )                       {
  for (let i      = 0; i < 3; i++) {
    if (ys.includes(xs[i])) return i;
  }
  return -1;
}

                 
                                                                                          
 
