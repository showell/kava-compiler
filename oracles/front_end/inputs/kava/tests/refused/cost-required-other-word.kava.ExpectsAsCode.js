function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}

              
             
 

function rows(k     , m     , n     )                                                  {
  let t      = 0;
  for (let j      = 0; j < n; ++j) t += scan(k);
  return t;
}

              
                   
 
