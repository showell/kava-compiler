// The near misses of the fifth pass's cost lies: functions reached through
// several calls that only read the walked array, another parameter read
// through an alias and a helper, destructuring into a fresh local, a Set
// made of a copy, a holder of no member of the family, and a helper
// given an array written in place (once a rest parameter, which the check
// now refuses: adversarial pass 13).
function f(xs       )                             {
  let s      = 0;
  for (let i      = 0; i < xs.length; i++) s += a();
  return s;
  function a()      {
    return b();
  }
  function b()      {
    return c();
  }
  function c()      {
    return xs[0];
  }
}

           
                                                  
 

function peek(p       )      {
  return p.length;
}

function g(a       , b       )                            {
  const c = b;
  let s      = 0;
  for (let i      = 0; i < a.length; i++) s += c.length + peek(b);
  return s;
}

           
                                                       
 

function note(p     , rest       )      {
  return p + rest.length;
}

function h(xs       )                             {
  const copy        = [...xs];
  const holder        = [1];
  let first = 0;
  let s      = 0;
  for (let i      = 0; i < xs.length; i++) {
    [first] = [xs[i]];
    s += holder[0] + note(0, [1]) + copy.length;
  }
  return s;
}

           
                                                  
 

print_line(`${f([1, 2])} ${g([3, 4], [5])} ${h([6, 7])}`);
