// refused: cost: the loop at line 6 walks `xs.length`, tied to `o`, which its body grows at line 8, so kava can't bound its trips by the claim `xs.length`: grow a fresh array instead, and walk it after the loop (line 6, column 3)
function f(xs       )                             {
  const n0 = xs.length;
  const o = { push: () => { if (xs.length < n0 * n0) xs.push(0); } };
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    o.push();
  }
  return s;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
