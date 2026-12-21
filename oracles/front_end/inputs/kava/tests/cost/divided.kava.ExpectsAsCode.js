// A size divided by a positive literal through kava's integer divisions,
// `divTrunc(e, k)` and `divFloor(e, k)`, is a part of `e`'s size, as
// `e / k` is: a loop to half a length is linear in it. The near miss, a
// divisor that is no literal, is refused/cost-divided-unknown.kava.
function halved(xs       )                             {
  const half = div_trunc(xs.length, 2);
  let s      = 0;
  for (let i      = 0; i < half; ++i) s += xs[i];
  return s;
}

                
                                                  
 

function thirds(xs       )                             {
  const third = div_floor(xs.length, 3);
  let s      = 0;
  for (let i      = 0; i < third; ++i) s += xs[i];
  return s;
}

                
                                                  
 

print_line(`${halved([4, 5, 6])} ${thirds([7, 8, 9])}`);
