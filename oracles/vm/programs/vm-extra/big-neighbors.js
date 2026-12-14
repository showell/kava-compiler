// holds: arithmetic that lands on 2^32's and 2^53's neighbours, not only
// constants that name them: 2^32 - 1 and 2^32 by a sum, a difference and
// products; 2^64 as a double; 2^53 - 1 with a remainder and a floored
// division; 2^53 + 2, the next double past 2^53.
console.log(4294967295 + 1, 2 ** 32 - 1, 65535 * 65537, 65536 * 65536);
console.log(2 ** 32 * 2 ** 32);
const max = 2 ** 53 - 1;
console.log(max, max % 10, Math.floor(max / 10), 2 ** 53 + 2);
