function f(xs: i64[]): i64                           {
  // A Map's row grown n^2 times through `get`, then walked.
  const m: Map<i64, i64[]> = new Map();
  m.set(0, []);
  for (const x of xs) {
    for (const y of xs) m.get(0).push(y);
  }
  const row = m.get(0);
  let t: i64 = 0;
  for (const v of row) {
    for (const z of xs) t += z;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
