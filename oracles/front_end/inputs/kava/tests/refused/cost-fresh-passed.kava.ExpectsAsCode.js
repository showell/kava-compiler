function fill(b       , xs       )       {
  for (const x of xs) {
    for (const y of xs) b.push(y);
  }
}
function f(xs       )                                {
  // A helper may grow what it is given unseen.
  const b        = [];
  fill(b, xs);
  let t      = 0;
  for (const v of b) {
    for (const z of xs) t += v + z;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
