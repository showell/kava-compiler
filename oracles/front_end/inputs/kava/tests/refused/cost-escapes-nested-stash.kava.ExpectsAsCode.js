// refused: cost: the loop at line 7 walks `xs`, which the function passes to `stash`, which lets it escape at line 5, where anything may grow it, so kava can't bound its trips by the claim `xs.length`: grow a fresh array instead, and walk it after the loop (line 7, column 3)
function f(xs       )                             {
  const n0 = xs.length;
  const keep          = [];
  stash(xs);
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) for (const k of keep) k.push(0);
  }
  return s;
  function stash(a       )       {
    keep.push(a);
  }
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
