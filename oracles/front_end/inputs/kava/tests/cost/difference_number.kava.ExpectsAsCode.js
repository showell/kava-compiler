// The near miss of refused/cost-claim-difference-array.kava: the
// smaller side a number parameter its `requires` bounds.
function f(n: i64, k: i64): i64                           cost linear(n - k) {
  let s: i64 = 0;
  for (let i: i64 = k; i < n; ++i) s += 1;
  return s;
}
           
                
 
print_line(`${f(3, 1)}`);
