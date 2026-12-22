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
