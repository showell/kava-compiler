function f(xs       )                             {
  let s      = 0;
  let r      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (r < xs.length * xs.length) { ++r; --i; }
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
