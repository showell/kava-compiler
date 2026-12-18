// Expression-bodied arrows with a result type: checked mode wraps each
// body in a block for its result's check, around a trap's call that starts
// or ends it (`(): boolean => a[1] > 15` was written `$kava_item({ ...`).
const a           = [10, 20, 30];
const f = ()          => a[1] > 15;
const at = (i     )         => a[i];
const pair = (i     , j     )         => a[i] + a[j];
const boxed = (i     )                => ({ v: a[i] });
const outer = (i     )         => a[i] + at(0);
const counts                      = new Map();
counts.set("x", 5);
const held = ()         => counts.get("x");
print_line(`${f()} ${at(2)} ${pair(0, 1)} ${boxed(1).v} ${outer(2)} ${held()}`);
const k = (x     )         => {
  const inner = ()         => a[x];
  return inner();
};
print_line(`${k(0)}`);
print_line(`${at(3)}`);
