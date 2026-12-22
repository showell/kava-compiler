function f(xs       )                             {
  const n0 = xs.length;
  let keep        = [];
  stash(xs);
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) grow();
  }
  return s;
  function stash(a       )       {
    keep = a;
  }
  function grow()       {
    keep.push(0);
  }
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
