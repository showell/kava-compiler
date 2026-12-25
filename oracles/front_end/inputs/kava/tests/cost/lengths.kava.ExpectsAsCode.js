// The near misses of the `.length` floors kava refuses
// (kava/tests/refused/cost-length-*): a loop may count up from, or down
// to, the length of a parameter typed as an array or a `string`, or of a
// local made from an array literal; and a down-loop's floor is judged as
// an up-loop's start is, so `k + 1` with `requires 0 <= k` holds.
function typed_array(n: i64, xs: i64[]): i64                {
  let count: i64 = 0;
  for (let j: i64 = xs.length; j < n; ++j) ++count;
  return count;
}

                     
                        
 

function typed_string(n: i64, s: string): i64                {
  let count: i64 = 0;
  for (let j: i64 = s.length; j < n; ++j) ++count;
  return count;
}

                      
                    
 

function literal(n: i64): i64                {
  let count: i64 = 0;
  const xs = ["a", "b", "c"];
  for (let j: i64 = xs.length; j < n; ++j) ++count;
  return count;
}

                 
             
 

function down_to_length(n: i64, xs: i64[]): i64                {
  let count: i64 = 0;
  for (let i: i64 = n; i > xs.length; --i) ++count;
  return count;
}

                        
                        
 

function down_plus(n: i64, k: i64): i64                                {
  let count: i64 = 0;
  for (let i: i64 = n; i > k + 1; --i) ++count;
  return count;
}

                   
                
 

print_line(`${typed_array(5, [1, 2])} ${typed_string(5, "ab")} ${literal(5)}`);
print_line(`${down_to_length(5, [1, 2])} ${down_plus(5, 0)}`);
