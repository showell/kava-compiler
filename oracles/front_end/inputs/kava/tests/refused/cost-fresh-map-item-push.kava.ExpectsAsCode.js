function f(xs       )                                {
  // A Map's row grown n^2 times through `get`, then walked.
  const m                  = new Map();
  m.set(0, []);
  for (const x of xs) {
    for (const y of xs) m.get(0).push(y);
  }
  const row = m.get(0);
  let t      = 0;
  for (const v of row) {
    for (const z of xs) t += z;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
