function f(from     , to     )                                                              {
  let t      = 0;
  for (let i      = 0; i < to; ++i) ++t;
  return t;
}
           
                
 
print_line(`${f(1, 4)}`);
