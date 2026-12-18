// One trap: 94906267 squared, past 2^53 - 1 but within int64, after
// 94906265 squared, just under it.
function kept(x     )      {
  return x;
}
const under      = kept(94906265);
const over      = kept(94906267);
print_line(`${under * under}`);
let product      = kept(1);
product *= over;
product *= over;
print_line(`${product}`);
