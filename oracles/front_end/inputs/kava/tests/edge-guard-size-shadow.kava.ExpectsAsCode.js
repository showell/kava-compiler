// A near miss of edge-guard-size.kava: a `size` generator's own `half`, a
// local, is another variable than the typed `half`, so its call takes no
// guard.
function half(n     )      { return div_trunc(n, 2); }
function scan(k     )                     {
  let count      = 0;
  for (let j      = 0; j < k; ++j) ++count;
  return count;
}
              
                        
                   
 
print_line(`${half(8)} ${scan(3)}`);
