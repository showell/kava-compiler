function f(xs: i64[]): i64                           {
  // A push in a callback runs as often as the callback is called.
  const ys: i64[] = [];
  xs.for_each((a) => ys.push(1));
  let t: i64 = 0;
  for (const a of xs) {
    for (const y of ys) t += y;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
