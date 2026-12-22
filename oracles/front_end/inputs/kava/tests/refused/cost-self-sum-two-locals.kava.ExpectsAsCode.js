function f(xs       )                             {
  let n      = xs.length;
  let m      = xs.length;
  for (const x of xs) { m = n + xs.length; n = m; }
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += 1;
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
