function f(xs: i64[]): i64                           {
  // Held in `h`, `b` may be grown through another name, unseen.
  const b: i64[] = [];
  const h: i64[][] = [b];
  for (const x of xs) {
    b.push(x);
  }
  let t: i64 = 0;
  for (const v of b) {
    for (const z of xs) t += z;
  }
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
