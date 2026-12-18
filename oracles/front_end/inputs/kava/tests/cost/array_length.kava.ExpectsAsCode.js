// A claimed array's length walked by name: in a difference, in a sum held
// by a local, alone, and passed to a callee, each traced to the claim's
// `ys.length`.
function difference(ys       )                             {
  let count      = 0;
  for (let j      = 0; j < ys.length - 0; j++) count++;
  return count;
}

                    
                                                  
 

function sum(ys       )                             {
  let count      = 0;
  const k = 1 + ys.length;
  for (let j      = 0; j < k; j++) count++;
  return count;
}

             
                                                  
 

function bound(ys       )                             {
  let count      = 0;
  for (let j      = 0; j < ys.length; j++) count++;
  return count;
}

               
                                                  
 

function scan(k     )                     {
  let count      = 0;
  for (let j      = 0; j < k; j++) count++;
  return count;
}

              
             
 

function passed(ys       )                             {
  return scan(ys.length);
}

                
                                                  
 

print_line(`${difference([5])} ${sum([5])} ${bound([5])} ${passed([5])}`);
