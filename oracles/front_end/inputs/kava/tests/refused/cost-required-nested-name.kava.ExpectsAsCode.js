function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function helper()      {
  function rows(k     , n     )                                {
    return k + n;
  }
  return rows(1, 2);
}
function rows(k     , n     )                                     {
  let t      = 0;
  for (let j      = 0; j < n; ++j) ++t;
  return t + scan(k);
}
              
                
 
print_line(`${scan(3)} ${helper()} ${rows(9, 4)}`);
