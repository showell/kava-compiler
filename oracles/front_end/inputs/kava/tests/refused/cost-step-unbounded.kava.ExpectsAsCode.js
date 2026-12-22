function strided(n     , step     )                                                  {
  let t      = 0;
  for (let i      = 0; i < n; i += step) ++t;
  return t;
}

                 
                
 

print_line(`${strided(6, 2)}`);
