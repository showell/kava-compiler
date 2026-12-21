// trap: kava: item read outside the array: `[]`
// A span's reads, `px[row + x]` for x in from..to, past the buffer's end:
// the first pixels print, and the read at the length traps there. A
// lowering that tests the span once before its loop must still come here.
function span_sum(px, row, from, to) {
	let sum = 0;
	for (let x = from; x < to; ++x) {
		const d = px[row + x];
		console.log(`${d}`);
		sum = sum + d;
	}
	return sum;
}
const px = [1, 2, 3, 4, 5, 6];
console.log(`${span_sum(px, 3, 0, 3)}`);
console.log(`${span_sum(px, 3, 1, 5)}`);
