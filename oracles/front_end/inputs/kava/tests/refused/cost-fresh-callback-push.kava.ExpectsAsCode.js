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
