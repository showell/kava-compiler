function f(xs       )                             {
  let n      = xs.length;
  for (const x of xs) n = x >= 0 ? n + xs.length : 0;
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += 1;
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
