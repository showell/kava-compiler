function f(xs       )                             {
  let n      = xs.length;
  let s      = 0;
  for (let i      = 0; i < n; ++i) {
    s += 1;
    if (n < xs.length * xs.length) n = n + 1;
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
