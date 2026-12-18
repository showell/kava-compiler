// The near miss of field-set-item-trap.kava: `+=` to a typed field whose
// object reads an item outside its array. Its made-up read walks the object
// again, so its trap was never lost; checked mode traps the read.
const rs               = [{ f: 1 }];
const xs        = [0];
function pick(ys              , k     )             {
  print_line(`pick ${k}`);
  return ys[0];
}
let i      = 3;
pick(rs, xs[i]).f += 2;
print_line(`${rs[0].f}`);
