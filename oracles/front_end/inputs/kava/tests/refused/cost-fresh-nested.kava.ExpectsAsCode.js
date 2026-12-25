function f(xs: i64[]): i64                           {
  // n^2 items, then n^3 work: kava/tests/cost/fresh.kava is the near miss.
  const ys: i64[] = [];
  for (const a of xs) {
    for (const b of xs) ys.push(a + b);
  }
  let t: i64 = 0;
  for (const a of xs) {
    for (const y of ys) t += y;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
