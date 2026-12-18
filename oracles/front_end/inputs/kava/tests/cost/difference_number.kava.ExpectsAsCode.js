// The near miss of refused/cost-claim-difference-array.kava: the
// smaller side a number parameter its `requires` bounds.
function f(n     , k     )                                                   {
  let s      = 0;
  for (let i      = k; i < n; i++) s += 1;
  return s;
}
           
                
 
print_line(`${f(3, 1)}`);
