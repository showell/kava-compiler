// refused: cost: the loop at line 12 walks `xs`, which its body passes to a call at line 14 that may grow it, so kava can't bound its trips by the claim `xs.length`: grow a fresh array instead, and walk it after the loop (line 12, column 3)
function grow(vs       )                    {
  vs.push(0);
  return 0;
}
              
               
 
function f(xs       )                             {
  const n0 = xs.length;
  let s      = 0;
  for (let i      = 0; i < xs.length; i++) {
    s += 1;
    if (xs.length < n0 * n0) grow(xs);
  }
  return s;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
