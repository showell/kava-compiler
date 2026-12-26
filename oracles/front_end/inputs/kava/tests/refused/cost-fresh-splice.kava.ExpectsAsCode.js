function f(xs: i64[]): i64 cost quadratic(xs.length) {
  // `unshift` grows it at the front: only `push(e)` grows a walked array.
  const b: i64[] = [];
  for (const x of xs) b.unshift(x);
  let t: i64 = 0;
  for (const v of b) t += v;
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
