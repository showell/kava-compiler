function scan(k: i32): i32 requires 0 <= k cost linear(k) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < k; ++i) ++t;
  return t;
}

              
             
 

function rows(k: i32, n: i32): i32 requires 0 <= k && k <= n cost quadratic(n) {
  k = k + n;
  let t: i32 = 0;
  for (let j: i32 = 0; j < n; ++j) t += scan(k);
  return t;
}

              
                
 
