function f(xs       )                             {
  const n0 = xs.length;
  let s      = 0;
  for (const x of xs) {
    s += 1;
    if (xs.length < n0 * n0) xs.push(x);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
