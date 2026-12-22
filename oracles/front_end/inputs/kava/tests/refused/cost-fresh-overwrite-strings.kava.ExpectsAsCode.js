function f(xs       )                                {
  const m = xs.length * xs.length;
  // Strings doubled under a counter write: fresh.kava's `overwritten`
  // overwrites numbers.
  const out           = [];
  for (const x of xs) out.push("s");
  for (const k of xs) {
    for (let i      = 0; i < out.length; ++i) {
      if (out[i].length < m) out[i] = out[i] + out[i];
    }
  }
  let t      = 0;
  for (let i      = 0; i < out.length; ++i) {
    const s         = out[i];
    if (s.includes("z")) t += 1;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
