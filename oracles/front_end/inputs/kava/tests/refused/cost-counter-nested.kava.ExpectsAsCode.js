function f(xs       , ys       )                                {
  let n      = 0;
  for (const x of xs) {
    for (const y of xs) ++n;
  }
  let s      = 0;
  for (const x of xs) {
    for (let i      = 0; i < n; ++i) s += 1;
  }
  return s;
}
           
                              
 
print_line(`${f([1], [2])}`);
