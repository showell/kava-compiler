function f(xs: i64[]): i64                        {
  // One write at index i * n makes the length n^2.
  const b: i64[] = [];
  for (let i: i64 = 0; i < xs.length; ++i) b[i * xs.length] = 1;
  let t: i64 = 0;
  for (const v of b) t += 1;
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
