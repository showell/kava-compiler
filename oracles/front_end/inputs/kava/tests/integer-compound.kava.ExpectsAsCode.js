// `+=`, `-=` and `*=` of a typed integer slot (x86/INTEGERS.md, slice 3):
// js-x86 does each in int64 where both sides are Integers, an i64's sums
// up to ±(2^53 - 1) and an i32's to its edges; a product past int64 traps
// by `jo` (trap-integer-product.kava), and each trap has a program of its
// own (trap-compound.kava, trap-append-long.kava). The near misses sit at
// each edge, by a variable, a literal, a call's result and an item read.
function kept(x     )      {
  return x;
}
function kept32(x     )      {
  return x;
}
const top      = 9007199254740991;

let up      = kept(top - 2);
up += 1;
up += kept(1);
let down      = kept(-top + 2);
down += -1;
down -= kept(1);
print_line(`${up} ${down}`);

let small      = kept32(2147483640);
small += 7;
let least      = kept32(-2147483641);
least -= 7;
let squared      = kept32(46340);
squared *= kept32(46340);
print_line(`${small} ${least} ${squared}`);

// In a loop, the sum used at once.
const steps        = [kept(3), -5, 0, kept(top - 10), -top + 10];
let total      = 0;
let seen      = 0;
for (let i      = 0; i < steps.length; ++i) {
  total += steps[i];
  seen = seen * 2 + total % 7;
}
print_line(`${total} ${seen}`);

// A product kept in int64 and a difference that stays inside.
let product      = kept(94906265);
product *= kept(94906265);
product -= kept(9007199136250225);
let mixed      = 6;
mixed += to_i64(kept32(-7));
print_line(`${product} ${mixed}`);
