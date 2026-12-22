function f(xs       , ys       )                             {
  let n      = 0;
  xs.for_each((x) => { ++n; });
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += 1;
  return s + xs.length;
}
           
                              
 
print_line(`${f([1], [2])}`);
