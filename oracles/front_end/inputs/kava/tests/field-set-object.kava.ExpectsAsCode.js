// The near miss of refused/field-set-object-refused.kava: the object of a
// plain `=` to a typed field is a call whose argument is the i32 it takes.
const pair               = [{ x: 1 }];
function at(xs              , k     )             {
  return xs[k];
}
at(pair, 0).x = 9;
print_line(`${pair[0].x}`);
