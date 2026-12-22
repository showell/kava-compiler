function f(from     , to     )                                                              {
  let t      = 0;
  for (let i      = from; i < to; ++i) ++t;
  return t;
}
           
                
 
print_line(`${f(4, 1)}`);
