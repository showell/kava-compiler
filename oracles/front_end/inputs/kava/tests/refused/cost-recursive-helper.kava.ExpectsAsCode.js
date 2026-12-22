function depth(n     )      {
  return n === 0 ? 0 : 1 + depth(n - 1);
}

function deepest(xs       )                             {
  let most      = 0;
  most = depth(xs.length);
  return most;
}

                 
                    
 
