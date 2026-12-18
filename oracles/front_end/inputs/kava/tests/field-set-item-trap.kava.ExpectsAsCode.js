// A plain `=` to a typed field whose object reads an item outside its
// array: checked mode traps the read. kava once dropped the object's walk on
// a plain `=` (KavaTypingExpressions.member_written), and wrote this with no
// `$kava_item`, so the bad read went on to `pick` (the design's case,
// `rs[i].f = 2`, lost the same check; here strip mode runs on cleanly).
// The near misses: field-compound-item-trap.kava (`+=`, never lost) and
// field-logical-item-trap.kava (`||=`, lost as `=` was).
const rs               = [{ f: 1 }];
const xs        = [0];
function pick(ys              , k     )             {
  print_line(`pick ${k}`);
  return ys[0];
}
let i      = 3;
pick(rs, xs[i]).f = 2;
print_line(`${rs[0].f}`);
