// refused: cost: the loop at line 10 walks `b.length`, and `b` is held in an array or an object written out at line 5, where another name may grow it unseen, so its size may pass n, past what the claim `xs.length` bounds: hold `b` by its own name alone; grow `b` only by `b.push(e)` with one argument, `b[b.length] = e`, an index write proved below `b.length`, or a reset to `[]` (line 10, column 3)
function f(xs       )                                {
  // Held in `h`, `b` may be grown through another name, unseen.
  const b        = [];
  const h          = [b];
  for (const x of xs) {
    b.push(x);
  }
  let t      = 0;
  for (const v of b) {
    for (const z of xs) t += z;
  }
  return t;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
