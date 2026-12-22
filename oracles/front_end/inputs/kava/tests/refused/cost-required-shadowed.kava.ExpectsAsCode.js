function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function rows(k     , n     , m     )                                                         {
  let t      = 0;
  function inner(k     )                      { return scan(k); }
  t += inner(m);
  return t;
}
              
                   
 
print_line(`${scan(3)} ${rows(2, 4, 5)}`);
