// The near misses of the `.length` floors kava refuses
// (kava/tests/refused/cost-length-*): a loop may count up from, or down
// to, the length of a parameter typed as an array or a `string`, or of a
// local made from an array literal; and a down-loop's floor is judged as
// an up-loop's start is, so `k + 1` with `requires 0 <= k` holds.
function typed_array(n     , xs       )                     {
  let count      = 0;
  for (let j      = xs.length; j < n; j++) count++;
  return count;
}

                     
                        
 

function typed_string(n     , s        )                     {
  let count      = 0;
  for (let j      = s.length; j < n; j++) count++;
  return count;
}

                      
                    
 

function literal(n     )                     {
  let count      = 0;
  const xs = ["a", "b", "c"];
  for (let j      = xs.length; j < n; j++) count++;
  return count;
}

                 
             
 

function down_to_length(n     , xs       )                     {
  let count      = 0;
  for (let i      = n; i > xs.length; i--) count++;
  return count;
}

                        
                        
 

function down_plus(n     , k     )                                     {
  let count      = 0;
  for (let i      = n; i > k + 1; i--) count++;
  return count;
}

                   
                
 

print_line(`${typed_array(5, [1, 2])} ${typed_string(5, "ab")} ${literal(5)}`);
print_line(`${down_to_length(5, [1, 2])} ${down_plus(5, 0)}`);
