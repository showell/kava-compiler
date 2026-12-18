// The near misses of refused/cost-spread-unnamed-* and cost-rest-*: a
// spread and a rest of the walked array, whose size the claim names.
function main(xs       )                             {
  const c        = [...xs];
  const [first, ...rest] = xs;
  c.push(xs.length);
  let s      = 0;
  for (const x of c) {
    s += x;
  }
  return s + rest.length;
}

              
                                                  
 

print_line(`${main([1, 2, 3])}`);
