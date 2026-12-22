function f(xs       )                             {
  // One write at index i * n makes the length n^2.
  const b        = [];
  for (let i      = 0; i < xs.length; ++i) b[i * xs.length] = 1;
  let t      = 0;
  for (const v of b) t += 1;
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
