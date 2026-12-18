// refused: type: `g` is given one array twice: `xs` (its parameter `b`) is, holds or is part of `xs` (its parameter `a`): give the call two arrays, copying one (`[...xs]`), or give it one (line 15, column 16)
function g(a       , b       )                            {
  const n0 = a.length;
  let s      = 0;
  for (const x of a) {
    s += 1;
    if (b.length < n0 * n0) b.push(0);
  }
  return s;
}
           
                                                      
 
function f(xs       )                             {
  return g(xs, xs);
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
