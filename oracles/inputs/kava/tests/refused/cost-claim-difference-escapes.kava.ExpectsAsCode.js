// refused: cost: the loop at line 6 walks `xs`, which the function stores by `push` at line 4, where anything may grow it, so kava can't bound its trips by the claim `xs.length - from`: grow a fresh array instead, and walk it after the loop (line 6, column 3)
let STASH          = [];
function main(xs       , from     )                                                                            {
  STASH.push(xs);
  let t      = 0;
  for (let i = from; i < xs.length; i++) t++;
  return t;
}

              
                                                     
 
