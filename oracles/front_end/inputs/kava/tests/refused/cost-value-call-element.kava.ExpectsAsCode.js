function f(xs       )                             {
  const n0 = xs.length;
  const fs = [grow];
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) fs[0]();
  }
  return s;
  function grow()       {
    xs.push(0);
  }
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
