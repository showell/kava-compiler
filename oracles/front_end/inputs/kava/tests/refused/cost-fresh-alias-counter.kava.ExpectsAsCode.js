function f(xs       )                                {
  // A counter over `b`, grown n^2 times through an alias, bounds a loop.
  const b        = [];
  for (const x of xs) {
    for (const y of xs) {
      const a = b;
      a.push(y);
    }
  }
  let k      = 0;
  for (const v of b) ++k;
  let t      = 0;
  for (let i      = 0; i < k; ++i) {
    for (const z of xs) t += z;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
