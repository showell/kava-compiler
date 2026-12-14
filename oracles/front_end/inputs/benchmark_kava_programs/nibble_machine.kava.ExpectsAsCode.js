// nibble_machine.kava: benchmark_races/nibble/nibble.js in typed KavaScript, the Nibble race's compiled contestant
// (js-x86's kava mode). The same machine, loops and output as nibble.js,
// with types: every number is an i64, as nibble_machine.roc's are U64s. The one
// change kava asked for, `Math.floor(a / b)` written `divTrunc(a, b)` (Roc's
// `//`), is in benchmark_races/nibble/README.md with its refusal.
//
// ROUNDS is the full size's; a run gives its own as its argument, `nibble
// ROUNDS`, as nibble_machine.roc takes it, so no compiler knows it before the run.
// With none, the run is the full size. It is read whole, as squares'
// squares_race.kava reads its own: `toI32` traps on a fraction or NaN, and `| 0` is
// the ToInt32 js-x86 proves an integer from.

const ROUNDS      = 21000; // about a minute compiled
const ACCEPTED      = 4;
const REJECTED      = 5;
const POINTS      = 16384;
const WANT      = 5596;
// Below every other const: js-x86 stops treating consts as constants after a statement that can run code.
const rounds      = process.argv.length > 2 ? toI32(Number(process.argv[2])) | 0 : ROUNDS;

// One line: zero accepts at 0, decr rejects at 0 or takes 1 from AX, mod2
// keeps AX's low bit, nada does nothing. A run that is done stays done.
function step(run     , op     )      {
  if (run > 3) return run;
  if (op === 1 && run === 0) return ACCEPTED;
  if (op === 2 && run === 0) return REJECTED;
  if (op === 2) return run - 1;
  if (op === 3) return run % 2;
  return run;
}

// f itself: true when the program accepts the input. A run that gets past
// line 6 still going rejects. `places` is each line's place, line 1 first:
// 4^5, 4^4, ... 4^0.
function f(bits     , places       )          {
  const input      = divTrunc(bits, 4096);
  const program      = bits % 4096;
  let run      = input;
  for (const place of places) run = step(run, divTrunc(program, place) % 4);
  return run === ACCEPTED;
}

function main(rounds     )       {
  const places        = [1024, 256, 64, 16, 4, 1];
  let total      = 0;
  let wrong      = 0;
  let first      = 0;
  for (let r      = 0; r < rounds; r++) {
    let count      = 0;
    for (let bits      = 0; bits < POINTS; bits++) {
      if (f(bits, places)) count = count + 1;
    }
    if (r === 0) first = count;
    if (count !== WANT) wrong = wrong + 1;
    total = total + count;
  }
  console.log("f is 1 at " + first + " of " + POINTS + " points");
  console.log(rounds + " rounds, " + total + " points where f is 1 in all");
  console.log(wrong === 0 ? "PASS" : "FAIL: " + wrong + " rounds counted another number");
}

main(rounds);
