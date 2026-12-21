// trap: kava: item read outside the array: `[]`
// A span that starts left of its row's first pixel, in row 0: the read at
// index -1 traps, as checked mode's does, before any pixel prints.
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
console.log(`${span_sum(px, 0, 0, 2)}`);
console.log(`${span_sum(px, 0, -1, 2)}`);
