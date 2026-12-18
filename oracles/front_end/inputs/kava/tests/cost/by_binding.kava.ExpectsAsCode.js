// The near misses of the seventh pass's cost lies: each call names a
// function the program declares, by that function's own binding, where the
// lies call a parameter, a local, a pattern's or a loop's name that only
// shares a declared function's name.
function g(a       )      {
  return a.length;
}

function apply(a       )      {
  return g(a);
}

function measured(xs       )                             {
  let s      = 0;
  for (let i      = 0; i < xs.length; i++) {
    s += apply(xs) + g(xs);
    const one      = 1;
    for (const y of [one]) s += g(xs) + y;
    s += peek();
  }
  return s;
  function peek()      {
    return xs.length;
  }
}

                  
                                                  
 

print_line(`${measured([1, 2, 3])}`);
