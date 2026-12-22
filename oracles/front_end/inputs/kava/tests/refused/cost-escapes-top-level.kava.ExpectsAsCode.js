let G        = [];
function stash(a       )       {
  G = a;
}
function growG()       {
  G.push(0);
}
function f(xs       )                             {
  const n0 = xs.length;
  stash(xs);
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) growG();
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
