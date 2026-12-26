function fill(b: i64[], xs: i64[]): void {
  for (const x of xs) {
    for (const y of xs) b.push(y);
  }
}
function f(xs: i64[]): i64 cost quadratic(xs.length) {
  // A helper may grow what it is given unseen.
  const b: i64[] = [];
  fill(b, xs);
  let t: i64 = 0;
  for (const v of b) {
    for (const z of xs) t += v + z;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
