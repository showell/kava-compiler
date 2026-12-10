// refused: cost: the loop at line 4 walks `xs`, which its body grows at line 6, so kava can't bound its trips by the claim `xs.length - from`: grow a fresh array instead, and walk it after the loop (line 4, column 3)
function main(xs       , from     )                                                                            {
  let t      = 0;
  for (let i = from; i < xs.length; i++) {
    t++;
    xs.push(1);
  }
  return t;
}

              
                                                     
 
