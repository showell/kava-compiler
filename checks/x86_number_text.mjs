// x86_number_text.mjs: the cases of scripts/x86_number_text.shale, node
// being the oracle (never in the product): a kava program printing each
// number once (numbers.kava) and node's text of each (numbers.expected),
// written into the folder given. The numbers are where programs print, not
// only uniform bits: every power of ten a double holds and past its ends,
// 1.5 and 7 times the middle ones, the edges (0, -0, 5e-324, the least
// normal and its neighbour, the most double, 2^53 and its neighbours, 1e21
// and below it, 1e-6 and 1e-7), short decimals, sums like 0.1 + 0.2, and
// 2500 uniform bit patterns from a fixed seed, then NaN and the infinities.
// A literal is node's own text of its number, so kava reads back the same
// double; console.log writes -0 as "-0".
//
//   node checks/x86_number_text.mjs <folder>

import { writeFileSync } from "node:fs";
import { join } from "node:path";

const folder = process.argv[2];
const view = new DataView(new ArrayBuffer(8));
const fromBits = (high, low) => { view.setUint32(0, high); view.setUint32(4, low); return view.getFloat64(0); };
let seed = 12345;
const next = () => { seed = (Math.imul(seed, 1103515245) + 12345) >>> 0; return seed; };

const numbers = [0, -0, 1, -1, 0.1, 0.2, 0.1 + 0.2, 1 / 3, 2 / 3, 5e-324, -5e-324, 2.2250738585072014e-308, 2.225073858507201e-308,
  1.7976931348623157e308, 9007199254740992, 9007199254740993, 9007199254740991, 1e21, 1e21 - 65536, 999999999999999900000,
  123456789012345680000, 1e-7, 1e-6, 1.5e-7, 123e-20, 4.35, 0.5, 1.5, 100, 1e20, 1e22, 1e23, 2 ** 52, 2 ** 54, 2 ** 63, 2 ** 64,
  2 ** -1022, 2 ** -1023, Math.PI, Math.E, 299792458, 6.02214076e23, 1.602176634e-19, 9.999999999999999e22, 12.5, -12.5,
  3.0000000000000004];
for (let e = -330; e <= 310; e++) numbers.push(Number("1e" + e));
for (let e = -20; e <= 25; e++) numbers.push(Number("1.5e" + e), Number("7e" + e));
for (let k = 1; k < 400; k++) numbers.push(k / 7, k / 1000, k * 0.1);
for (let i = 0; i < 2500; i++) {
  const x = fromBits(next(), next());
  if (Number.isFinite(x)) numbers.push(x);
}

const text = (x) => (Object.is(x, -0) ? "-0" : String(x));
const literal = (x) => (Object.is(x, -0) ? "-0" : x < 0 ? "-" + String(-x) : String(x));
const program = numbers.map((x) => "console.log(" + literal(x) + ");").join("\n") + "\nconsole.log(NaN, Infinity, -Infinity);\n";
const expected = numbers.map(text).join("\n") + "\nNaN Infinity -Infinity\n";
writeFileSync(join(folder, "numbers.kava"), program);
writeFileSync(join(folder, "numbers.expected"), expected);
