function grow(vs       )                    {
  vs.push(0);
  return 0;
}
              
               
 
function f(xs       )                             {
  const n0 = xs.length;
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) grow(xs);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
