// refused: cost: `b.unshift` at line 5 walks `b.length`, and `b` is grown by `unshift` at line 5, so its size may pass n, past what the claim `xs.length` bounds: grow `b` only by `b.push(e)` with one argument, `b[b.length] = e`, an index write proved below `b.length`, or a reset to `[]` (line 5, column 25)
function f(xs       )                                {
  // `unshift` grows it at the front: only `push(e)` grows a walked array.
  const b        = [];
  for (const x of xs) b.unshift(x);
  let t      = 0;
  for (const v of b) t += v;
  return t;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
