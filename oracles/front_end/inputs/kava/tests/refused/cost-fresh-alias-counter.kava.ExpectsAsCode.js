function f(xs: i64[]): i64 cost quadratic(xs.length) {
  // A counter over `b`, grown n^2 times through an alias, bounds a loop.
  const b: i64[] = [];
  for (const x of xs) {
    for (const y of xs) {
      const a = b;
      a.push(y);
    }
  }
  let k: i64 = 0;
  for (const v of b) ++k;
  let t: i64 = 0;
  for (let i: i64 = 0; i < k; ++i) {
    for (const z of xs) t += z;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
