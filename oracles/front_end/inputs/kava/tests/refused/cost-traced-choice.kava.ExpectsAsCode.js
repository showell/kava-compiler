function f(xs       , ys       )                             {
  const zs = xs.length > 0 ? ys : xs;
  let s      = 0;
  for (const z of zs) s += z;
  return s;
}
           
                              
 
print_line(`${f([1], [2])}`);
