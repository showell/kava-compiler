function f(xs       )                                {
  // n = n + 1 in nested loops: n^2, then a loop to n inside a loop.
  let n      = 0;
  for (const a of xs) {
    for (const b of xs) n = n + 1;
  }
  let t      = 0;
  for (const a of xs) {
    for (let i      = 0; i < n; ++i) t += i;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
