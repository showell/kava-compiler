function f(xs       )                             {
  let s      = 0;
  let r      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (i === xs.length - 1 && r < xs.length) { ++r; i = -1; }
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
