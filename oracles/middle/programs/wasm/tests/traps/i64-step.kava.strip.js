// trap: kava: i64 overflow: `++`
// An i64 counter stepped past 2^53 - 1 traps (wasm/roc/LowerTraps.roc,
// `range_guarded`), after the steps that fit.
let n = 9007199254740989;
for (let i = 0; i < 4; ++i) {
  ++n;
  console.log(`${n}`);
}
