// A closure a const holds, called where typed code wants its answer. The
// near miss is closure-state.kava.
function makeRandom(seed) {
  let state = seed;
  return (n) => {
    state = (state * 75 + 74) % 65537;
    return state % n;
  };
}

const random = makeRandom(2026);
const drawn      = random(10);
print_line(`${drawn}`);
