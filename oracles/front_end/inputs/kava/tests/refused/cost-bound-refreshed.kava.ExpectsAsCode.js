// refused: cost: the loop at line 6 walks `m`, tied to `xs`, which its body grows at line 9, so kava can't bound its trips by the claim `xs.length`: grow a fresh array instead, and walk it after the loop (line 6, column 3)
function f(xs       )                             {
  const n0 = xs.length;
  let m = xs.length;
  let s      = 0;
  for (let i      = 0; i < m; i++) {
    s += 1;
    if (xs.length < n0 * n0) {
      xs.push(0);
      m = xs.length;
    }
  }
  return s;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
