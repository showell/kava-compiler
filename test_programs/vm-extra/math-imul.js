// holds: Math.imul, the 32-bit wrapping multiply: small products; products
// past 2^31 that wrap, in both signs; -2^31 * -1, which wraps to itself;
// 0x7fffffff * 0x7fffffff; arguments taken by ToInt32 (a fraction
// truncated, -0, NaN and the infinities as 0, 2^32 + 3 as 3, -2^31 - 1 as
// 2^31 - 1); and a short FNV-1a loop over a string's character codes.
console.log(Math.imul(3, 4), Math.imul(-3, 4), Math.imul(-3, -4), Math.imul(0, 7));
console.log(Math.imul(65536, 32768), Math.imul(65536, 65536), Math.imul(123456789, 987654321));
console.log(Math.imul(-65536, 32768), Math.imul(-123456789, 987654321), Math.imul(2147483647, 2));
console.log(Math.imul(-2147483648, -1), Math.imul(-2147483648, 2), Math.imul(2147483647, 2147483647));
console.log(Math.imul(2.5, 3), Math.imul(-2.5, 3), Math.imul(-0, 5), Math.imul(NaN, 5));
console.log(Math.imul(Infinity, 5), Math.imul(4294967299, 5), Math.imul(-2147483649, 1), Math.imul(1e20, 3));
const text = "kava";
let h = -2128831035;
for (let i = 0; i < text.length; ++i) {
  h = (h ^ text.charCodeAt(i)) | 0;
  h = Math.imul(h, 16777619);
}
console.log(h, h >>> 0);
