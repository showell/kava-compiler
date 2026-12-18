// refused: cost: `grow` at line 2 takes a rest parameter `...`, but a function the cost check reads (a claimed one, one its calls reach, or one written inside either) takes each parameter as a plain name, with its type, and nothing else: take an array by name (line 2, column 21)
function grow(p, ...rest) {
  return p;
}
function f(xs       )                             {
  const n0 = xs.length;
  let s      = 0;
  for (let i      = 0; i < xs.length; i++) {
    s += 1;
    if (xs.length < n0 * n0) grow(0, i);
  }
  return s;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
