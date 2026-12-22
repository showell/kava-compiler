function g(a       , b                 )                            {
  const n0 = a.length;
  let s      = 0;
  for (let i      = 0; i < a.length; ++i) {
    s += 1;
    if (b.length < n0 * n0) ++b.length;
  }
  return s;
}
           
                                   
 
function f(xs       )                             {
  return g(xs, { length: 0 });
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
