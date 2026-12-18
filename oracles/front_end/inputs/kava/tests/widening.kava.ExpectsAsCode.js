// An i32 widens to a number and to an i64 with no conversion written,
// since every i32 is both exactly (kava/LANGUAGE.md, 2.1). The campfire
// port (canvas/campfire/campfire.kava) typed 17 loop counters `number` to
// dodge a `toNumber` at every use (canvas/campfire/FRICTION.md), and the
// wasm ports (kava/tests/wasm/) wrote the same conversions by hand.
function scale(x        , k        )         {
  return x * k;
}

function next(n     )      {
  return n + 1;
}

const words           = ["a", "b", "c"];
let seen      = 0;
for (let i      = 0; i < words.length; i++) {
  seen += 1;
}
print_line(`${seen}`);

const i      = 7;
const half         = i / 2;
print_line(`${half} ${i ** 2}`);
const mixed         = i + 0.5;
print_line(`${mixed} ${scale(i, 1.5)} ${next(i)}`);
const wide      = i;
const sum      = wide + i;
print_line(`${wide} ${sum}`);
const big      = 2147483647;
const past      = big + words.length;
print_line(`${past}`);
