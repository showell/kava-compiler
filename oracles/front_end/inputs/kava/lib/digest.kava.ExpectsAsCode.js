// kava/lib/digest.kava: a frame's digest line, for the checks alone. A
// scene's digest program (canvas/campfire/digest.program,
// canvas/corner/digest.program) puts it in; no page's module holds it.

// A frame's line for the checks: its polygon count and checksums of the
// coordinates, the colours and the order, as each scene's digest.mjs
// prints them of its JS twin.
function print_digest(t        , polys           )       {
	let coords         = 0;
	let colours         = 0;
	let order         = 0;
	let at         = 0;
	for (const p of polys) {
		for (const v of p.pts) coords += v;
		colours += p.r + 3 * p.g + 7 * p.b + 11 * p.a + 13 * to_number(p.add);
		++at;
		order += at * (to_number(p.layer) + p.depth);
	}
	print_line(`${"t=" + t + " polygons=" + polys.length + " coords=" + math_round(coords * 1000) + " colours=" + math_round(colours * 1000) + " order=" + math_round(order)}`);
}
