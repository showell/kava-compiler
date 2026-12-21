// The digest of the font's demo that canvas/font/digest.mjs prints from
// font.js and demo.js under node: the polygon count, checksums of the
// coordinates, the colours and the order, and the glyphs whose holes found
// no outline. canvas/font/kava_check.shale puts kava/lib/font.kava and
// canvas/font/demo.kava in front of this, runs it checked and stripped, and
// holds both to digest.mjs's lines.

function digest_demo()       {
	const polys                = font_demo();
	let coords         = 0;
	let points         = 0;
	let colours         = 0;
	let order         = 0;
	let at         = 0;
	for (const p of polys) {
		for (const v of p.pts) {
			coords += v;
			points += 1;
		}
		colours += p.r + 3 * p.g + 7 * p.b + 11 * p.a + 13 * to_number(p.add);
		++at;
		order += at * (to_number(p.layer) + p.depth);
	}
	print_line(`${"polygons=" + polys.length + " points=" + points / 2 + " coords=" + Math.round(coords * 1000) + " colours=" + Math.round(colours * 1000) + " order=" + Math.round(order) + " faults=" + font_faults()}`);
	print_line(`${"width ROC=" + Math.round(font_width("ROC", 11, 0.055) * 1000) + " 91:23=" + Math.round(font_width("91:23", 11, 0.055) * 1000) + " GOAL=" + Math.round(font_width("GOALLLLLL!", 60, 0.03) * 1000)}`);
}

function main()       {
	digest_demo();
}

main();
