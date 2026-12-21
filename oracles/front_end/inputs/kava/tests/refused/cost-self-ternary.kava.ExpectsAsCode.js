// refused: cost: the loop at line 4 walks `xs`, tied to `n`, which its body hands on at line 4, so kava can't bound its trips by the claim `xs.length`: grow a fresh array instead, and walk it after the loop (line 4, column 3)
function f(xs       )                             {
  let n      = xs.length;
  for (const x of xs) n = x >= 0 ? n + xs.length : 0;
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += 1;
  return s;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
