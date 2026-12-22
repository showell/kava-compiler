// kava/lib/hash.kava: the seeded hash, a scene's source of repeatable
// randomness: math_imul written out, lowbias32's mixing constants and the
// golden-ratio seed step.

// math_imul, written out: an i32 `*` traps past its range, so the 16-bit
// halves are multiplied in numbers (each product and sum exact below 2^53)
// and wrapped by `wrapI32`.
function imul(a: i32, b: i32): i32 {
	const au: number = to_number(a >>> 0);
	const bu: number = to_number(b >>> 0);
	const ahi: number = math_floor(au / 65536);
	const alo: number = au - ahi * 65536;
	const bhi: number = math_floor(bu / 65536);
	const blo: number = bu - bhi * 65536;
	return to_i32_wrapped((ahi * blo + alo * bhi) * 65536 + alo * blo);
}

const MIX_FIRST: i32 = 0x7feb352d;
const MIX_SECOND: i32 = to_i32_wrapped(0x846ca68b);
const SEED_GOLDEN: i32 = to_i32_wrapped(0x9e3779b1);

// A 32-bit integer hash (lowbias32), the seeded PRNG: [0, 1).
function mix32(x: i32): number {
	let h: i32 = x;
	h = h ^ to_i32(h >>> 16);
	h = imul(h, MIX_FIRST);
	h = h ^ to_i32(h >>> 15);
	h = imul(h, MIX_SECOND);
	h = h ^ to_i32(h >>> 16);
	return to_number(h >>> 0) / 4294967296;
}
