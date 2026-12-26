function f(xs: i64[]): i64 cost quadratic(xs.length) {
  // An alias made in the inner loop grows `b` n^2 times: fresh.kava's
  // `aliased` reads through one and grows nothing.
  const b: i64[] = [];
  for (const x of xs) {
    for (const y of xs) {
      const a = b;
      a.push(y);
    }
  }
  let t: i64 = 0;
  for (const v of b) {
    for (const z of xs) t += v + z;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
