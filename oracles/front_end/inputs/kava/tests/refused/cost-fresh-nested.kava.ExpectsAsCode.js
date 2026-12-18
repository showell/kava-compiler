// refused: cost: the loop at line 10 walks `ys.length`, and `ys` is grown by `push` inside nested loops at line 6, whose trips multiply, so its size may pass n, past what the claim `xs.length` bounds: grow it at most once a trip of one loop (`push`, `++`), or walk what it is built from instead (line 10, column 5)
function f(xs       )                                {
  // n^2 items, then n^3 work: kava/tests/cost/fresh.kava is the near miss.
  const ys        = [];
  for (const a of xs) {
    for (const b of xs) ys.push(a + b);
  }
  let t      = 0;
  for (const a of xs) {
    for (const y of ys) t += y;
  }
  return t;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
