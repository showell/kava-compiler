// A divisor that is no literal may be anything, even below 1, so the
// quotient is no part of the size: the near miss of cost/divided.kava.
function halved(xs       , k     )                             {
  const half = div_trunc(xs.length, k);
  let s      = 0;
  for (let i      = 0; i < half; ++i) s += i;
  return s;
}

                
                       
 

print_line(`${halved([4, 5, 6], 2)}`);
