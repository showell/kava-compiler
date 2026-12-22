function f(xs       , ys       )                             {
  let s      = 0;
  xs = ys;
  for (const x of xs) s += x;
  return s;
}
           
                              
 
print_line(`${f([1], [2])}`);
