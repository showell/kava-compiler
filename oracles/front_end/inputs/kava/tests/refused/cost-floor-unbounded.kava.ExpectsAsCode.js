function from_start(n     , from     )                                        {
  let t      = 0;
  for (let i      = from; i < n; ++i) ++t;
  return t;
}

                    
                
 

print_line(`${from_start(3, 1)}`);
