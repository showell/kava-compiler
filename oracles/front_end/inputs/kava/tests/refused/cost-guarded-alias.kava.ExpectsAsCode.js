function g(a       , b       )                            {
  const n0 = a.length;
  const c = b;
  let s      = 0;
  for (let i      = 0; i < a.length; ++i) {
    s += 1;
    if (c.length < n0 * n0) c.push(0);
  }
  return s;
}
           
                        
 
function f(xs       )                             {
  return g(xs, xs);
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
