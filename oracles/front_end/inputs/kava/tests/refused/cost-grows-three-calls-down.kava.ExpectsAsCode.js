// refused: cost: the loop at line 5 walks `xs`, which its body grows at line 17, so kava can't bound its trips by the claim `xs.length`: grow a fresh array instead, and walk it after the loop (line 5, column 3)
function f(xs       )                             {
  const n0 = xs.length;
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) a();
  }
  return s;
  function a() {
    b();
  }
  function b() {
    c();
  }
  function c() {
    xs.push(0);
  }
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
