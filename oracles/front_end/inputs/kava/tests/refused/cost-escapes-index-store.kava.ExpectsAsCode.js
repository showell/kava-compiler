function f(xs       )                             {
  const n0 = xs.length;
  const keep          = [[]];
  keep[0] = xs;
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) for (const k of keep) k.push(0);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
