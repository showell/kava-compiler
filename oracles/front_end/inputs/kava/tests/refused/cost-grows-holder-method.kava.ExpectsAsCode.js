function f(xs       )                             {
  // A holder's method result (`h.slice(0, 1)`) is read as an element of the
  // holder, as `m.get(0)` is, so a growth through it is held to the claim.
  const n0 = xs.length;
  const h          = [xs];
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) h.slice(0, 1).push([0]);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
