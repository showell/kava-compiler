// Divisions and remainders by literal divisors, which js-to-wasm makes by
// the divisor's way (x86/roc/ConstantDivisor.roc): a power of two's shift
// and mask, 1's, and any other size's division by a constant, over
// dividends of both signs on and either side of each divisor's multiples
// (a negative near miss among them) and at 2^53's edges; and a function put
// in line whose integer parameter stays an integer, as the Nibble race's
// `step` is. Each value is printed as text, where -0 is 0.
function rests(x     )         {
  return x % 4 + "," + x % 2 + "," + x % 1 + "," + x % 7 + "," + x % 4096;
}
function quotients(x     )         {
  return div_trunc(x, 4) + "," + div_trunc(x, 1) + "," + div_trunc(x, 10) + "," + div_floor(x, 4) + "," + div_floor(x, 3);
}
function step(run     , op     )      {
  if (run > 3) return run;
  if (op === 1 && run === 0) return 4;
  if (op === 2) return run - 1;
  if (op === 3) return run % 2;
  return run;
}
function machine(bits     , places       )      {
  let run      = div_trunc(bits, 16);
  const program      = bits % 16;
  for (const place of places) run = step(run, div_trunc(program, place) % 4);
  return run;
}
const near        = [-4097, -4096, -4095, -9, -8, -7, -5, -4, -3, -2, -1, 0, 1, 2, 3, 4, 5, 7, 8, 9, 4095, 4096, 4097];
const parts           = [];
for (const x of near) parts.push(rests(x) + "/" + quotients(x));
print_line(parts.join(" "));
const edge      = 9007199254740991;
print_line(`${rests(edge)} ${rests(-edge)} ${quotients(edge)} ${quotients(-edge)}`);
const places        = [4, 1];
let total      = 0;
for (let bits      = -64; bits < 64; ++bits) total = (total * 3) % 1000003 + machine(bits, places);
print_line(`${total}`);
