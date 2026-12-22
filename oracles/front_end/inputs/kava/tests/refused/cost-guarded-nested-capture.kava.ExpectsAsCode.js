function g(a       , b       )                            {
  const n0 = a.length;
  let s      = 0;
  for (let i      = 0; i < a.length; ++i) {
    s += 1;
    if (b.length < n0 * n0) grow();
  }
  return s;
  function grow()       {
    add(b);
  }
  function add(p       )       {
    p.push(0);
  }
}
           
                        
 
function f(xs       )                             {
  return g(xs, xs);
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
