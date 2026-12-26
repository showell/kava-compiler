function depth(n: i64): i64 {
  return n === 0 ? 0 : 1 + depth(n - 1);
}

function deepest(xs: i64[]): i64 cost linear(xs.length) {
  let most: i64 = 0;
  most = depth(xs.length);
  return most;
}

                 
                    
 
