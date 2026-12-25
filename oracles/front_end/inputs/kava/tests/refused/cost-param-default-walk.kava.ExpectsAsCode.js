// Adversarial pass 13: a claimed callee's default value `k =
// a.indexOf("x")` walks a, and main calls it once per index.
function h(a, k = a.index_of("x"))               {
  return k;
}

           
                         
 

function main(xs: string[]): i64                        {
  let t: i64 = 0;
  for (const s of xs) { h(s); ++t; }
  return t;
}

              
                                   
 
print_line(`${main(["a", "b"])}`);
