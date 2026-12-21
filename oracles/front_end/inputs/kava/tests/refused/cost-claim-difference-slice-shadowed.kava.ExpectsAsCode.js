// refused: cost: `ys.slice` at line 6 walks `ys.length`, which the claim's size `to - from` doesn't name, so nothing bounds it by n: claim `cost linear(to - from + ys.length)` (line 6, column 19)
function main(from     , to     , ys       )                                                              {
  let t      = 0;
  {
    const to = ys.length;
    const zs = ys.slice(from, to);
    t = to_i32(zs.length);
  }
  return t;
}

              
                                                        
 
