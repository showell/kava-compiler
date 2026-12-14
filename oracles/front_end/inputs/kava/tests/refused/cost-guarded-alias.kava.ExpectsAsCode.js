// refused: cost: the loop at line 6 walks `a.length`, tied to `c`, another parameter its body may grow at line 8, which a call may pass the walked array for, so kava can't bound its trips by the claim `a.length`: grow a fresh array instead, and walk it after the loop (line 6, column 3)
function g(a       , b       )                            {
  const n0 = a.length;
  const c = b;
  let s      = 0;
  for (let i      = 0; i < a.length; i++) {
    s += 1;
    if (c.length < n0 * n0) c.push(0);
  }
  return s;
}
           
                                                      
 
function f(xs       )                             {
  return g(xs, xs);
}
           
                                                  
 
console.log(f([1, 2, 3]));
