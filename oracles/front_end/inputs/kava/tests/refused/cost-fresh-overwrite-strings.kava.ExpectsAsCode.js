function f(xs: i64[]): i64                           {
  const m = xs.length * xs.length;
  // Strings doubled under a counter write: fresh.kava's `overwritten`
  // overwrites numbers.
  const out: string[] = [];
  for (const x of xs) out.push("s");
  for (const k of xs) {
    for (let i: i32 = 0; i < out.length; ++i) {
      if (out[i].length < m) out[i] = out[i] + out[i];
    }
  }
  let t: i64 = 0;
  for (let i: i32 = 0; i < out.length; ++i) {
    const s: string = out[i];
    if (s.includes("z")) t += 1;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
