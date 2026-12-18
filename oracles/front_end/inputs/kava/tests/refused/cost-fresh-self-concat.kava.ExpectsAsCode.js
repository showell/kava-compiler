// refused: cost: `ys.concat` at line 7 walks `ys.length`, and `ys` is written from its own value at line 7, again each trip of a loop, so its size may pass n, past what the claim `xs.length` bounds: grow it at most once a trip of one loop (`push`, `++`), or walk what it is built from instead (line 7, column 31)
function f(xs       )                                {
  // n items concatenated n times: n^2 long.
  const zs        = [];
  for (const a of xs) zs.push(1);
  let ys        = [];
  for (const a of xs) ys = ys.concat(zs);
  return ys.length;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
