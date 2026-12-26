function pairs(xs: i64[]): i64[] cost linear(xs.length) {
  xs.flat_map((x) => [x, x]);
  return xs;
}

               
                    
 
