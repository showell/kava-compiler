function f(xs: i64[]): i64 cost quadratic(xs.length) {
  // n = n + 1 in nested loops: n^2, then a loop to n inside a loop.
  let n: i64 = 0;
  for (const a of xs) {
    for (const b of xs) n = n + 1;
  }
  let t: i64 = 0;
  for (const a of xs) {
    for (let i: i64 = 0; i < n; ++i) t += i;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
