function f(xs       )                                {
  // A callback hands `b` to `grow`, which grows it once a call, n calls:
  // fresh.kava's `looked_up` reads it in a callback as a receiver alone.
  const b        = [];
  xs.for_each((x) => grow(b));
  for (const x of xs) {
    b.push(x);
  }
  let t      = 0;
  for (const v of b) {
    for (const z of xs) t += v + z;
  }
  return t;
}
function grow(a       )       {
  a.push(0);
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
