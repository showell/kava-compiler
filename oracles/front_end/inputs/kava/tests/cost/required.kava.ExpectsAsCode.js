// A claim's size may lean on the function's own proved `requires`: `rows`
// claims quadratic(n) and calls `scan(k)`, claimed linear(k), n times.
// Nothing names `k` in `n`, but `requires k <= n` bounds it, KavaContracts
// proves it at every call, and `k` keeps its entry value, so the call is
// linear in n.
function scan(k: i32): i32                 cost linear(k) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < k; ++i) ++t;
  return t;
}

              
             
 

function rows(k: i32, n: i32): i32                           cost quadratic(n) {
  let t: i32 = 0;
  for (let j: i32 = 0; j < n; ++j) t += scan(k);
  return t;
}

              
                
 

print_line(`${scan(3)} ${rows(2, 4)}`);
