// refused: defaults: `h`'s parameter `k` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 4, column 15)
// Adversarial pass 13: a claimed callee's default value `k =
// a.indexOf("x")` walks a, and main calls it once per index.
function h(a, k = a.index_of("x"))               {
  return k;
}

           
                         
 

function main(xs          )                             {
  let t      = 0;
  for (const s of xs) { h(s); ++t; }
  return t;
}

              
                                                
 
print_line(`${main(["a", "b"])}`);
