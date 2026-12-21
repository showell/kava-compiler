// refused: cost: the loop at line 8 walks `ys.length`, and `ys` is grown by `push` inside a callback or a nested function at line 5, whose calls kava can't count, so its size may pass n, past what the claim `xs.length` bounds: grow it at most once a trip of one loop (`push`, `++`), or walk what it is built from instead (line 8, column 5)
function f(xs       )                                {
  // A push in a callback runs as often as the callback is called.
  const ys        = [];
  xs.for_each((a) => ys.push(1));
  let t      = 0;
  for (const a of xs) {
    for (const y of ys) t += y;
  }
  return t;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
