// KavaScript's polygon font: the broadcast graphics' letters as polygons
// the scene's raster fills (canvas/campfire/raster.js, nonzero winding), so
// the text in the picture is drawn by KavaScript as everything else is, and
// comes out the same under node and compiled to wasm.
//
// kava has no modules yet: a scene's build puts this text in front of the
// scene's own (canvas/font/kava_check.shale), and strip mode writes it as
// the classic script canvas/font/font.js (canvas/font/font_js.shale), as
// kava/lib/math.kava is placed (kava/README.md, "A stopgap library").
//
// **The look.** A bold squared sans, as a stadium's scoreboard and a
// broadcast's score bug draw it: straight stems, 45° chamfers where a
// letter would round, every stroke a fifth of the cap height. The glyphs
// are drawn on a grid 20 units tall (y down, 0 the cap line and 20 the
// baseline), stems 4 units wide, most letters 14 wide, the digits 13 wide
// each so a clock's and a score's figures line up. A slant shears a glyph
// about its baseline, which gives the italic of GOAL and REPLAY.
//
// **The glyphs.** A to Z, 0 to 9, the space, and `:` `'` `+` `-` `–` `.`
// `/` `!` `·`; a to z draw as A to Z (no lowercase yet), and any other
// character draws as the hollow box of a missing glyph, so it shows.
//
// **One polygon a glyph's part.** A part is one outline with its counters
// (the holes in A, B, D, O, P, Q, R, 0, 6, 8 and 9) bridged in, so it is a
// single list of points: each hole is walked against the outline, joined to
// it by a cut along a row, there and back. The cut is horizontal, so the
// raster never sees it (a flat edge crosses no row's center) and canvas
// fills no area along it. No two polygons of a glyph overlap, so a fading
// word blends evenly. Only `:`, `!` and the box have two parts.
//
// **The API.** `font_draw(text, x, y, style, out)` pushes the text's
// polygons onto `out`, in the scene's polygon record, with (x, y) the top
// left of its first capital and `style.size` the cap height in pixels;
// `font_width(text, size, spacing)` is the width of its ink, so a caller
// right-aligns or centres it. `style.spacing` adds that fraction of the
// size between letters, and `style.slant` shifts a point right by that
// fraction of its height above the baseline (the width leaves it out).
// `font_codes_draw` and `font_codes_width` take the text as its UTF-16 code
// units, an `i32[]`, for a target that can't read a string's characters.




// The grid's cap height, and the room after each glyph, in its units.
const FONT_CAP = 20; if (!(typeof FONT_CAP === "number")) $kava_fail("kava: type FONT_CAP: number failed (font.kava, line 45)");
const FONT_GAP = 3; if (!(typeof FONT_GAP === "number")) $kava_fail("kava: type FONT_GAP: number failed (font.kava, line 46)");

// The glyphs, built at the first use from font_outlines: glyph s's code is
// FONT_CODES[s], and from FONT_AT[s] on FONT_DATA holds its advance, its
// part count and each part as a point count and its points, in grid units.
// Glyph 0 is the missing glyph's box. FONT_FAULTS gets the code of each
// glyph whose hole found no outline to its left (an outline's mistake).
const FONT_CODES = []; if (!((Array.isArray(FONT_CODES) && FONT_CODES.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type FONT_CODES: i32[] failed (font.kava, line 53)");
const FONT_AT = []; if (!((Array.isArray(FONT_AT) && FONT_AT.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type FONT_AT: i64[] failed (font.kava, line 54)");
const FONT_DATA = []; if (!((Array.isArray(FONT_DATA) && FONT_DATA.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type FONT_DATA: number[] failed (font.kava, line 55)");
const FONT_FAULTS = []; if (!((Array.isArray(FONT_FAULTS) && FONT_FAULTS.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type FONT_FAULTS: i32[] failed (font.kava, line 56)");

// Twice the signed area of a closed list of points: its sign says which
// way round they go.
function font_area2(pts) {
	const n = $kava_div_i64(pts.length, 2, "`divTrunc`", "font.kava, line 61, column 17"); if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (font.kava, line 61)");
	let sum = 0; if (!(typeof sum === "number")) $kava_fail("kava: type sum: number failed (font.kava, line 62)");
	for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "font.kava, line 63, column 31"), i - 1)) {
		const j = $kava_i64(i + 1, "`+`", "font.kava, line 64, column 20") === n ? 0 : $kava_i64(i + 1, "`+`", "font.kava, line 64, column 38"); if (!($kava_is_i64(j))) $kava_fail("kava: type j: i64 failed (font.kava, line 64)");
		sum += $kava_item(pts, ($kava_i64(2 * i, "`*`", "font.kava, line 65, column 16")), "`[]`", "font.kava, line 65, column 13") * $kava_item(pts, ($kava_i64($kava_i64(2 * j, "`*`", "font.kava, line 65, column 29") + 1, "`+`", "font.kava, line 65, column 33")), "`[]`", "font.kava, line 65, column 26") - $kava_item(pts, ($kava_i64(2 * j, "`*`", "font.kava, line 65, column 46")), "`[]`", "font.kava, line 65, column 43") * $kava_item(pts, ($kava_i64($kava_i64(2 * i, "`*`", "font.kava, line 65, column 59") + 1, "`+`", "font.kava, line 65, column 63")), "`[]`", "font.kava, line 65, column 56");
	}
	{ const result = sum; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (font.kava, line 60)"); return result; }
}

// Items `from` to `to` (not included) of `spec`, as their own list.
function font_points(spec, from, to) {
	const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type out: number[] failed (font.kava, line 72)");
	for (let k = from; k < to; (k = $kava_i64(k + 1, "`++`", "font.kava, line 73, column 35"), k - 1)) out.push($kava_item(spec, (k), "`[]`", "font.kava, line 73, column 52"));
	{ const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (font.kava, line 71)"); return result; }
}

// The outline with `hole` bridged in: the hole's leftmost point is joined
// to the nearest edge of the outline to its left along its row, and the
// hole is walked the other way round from the outline, so nonzero winding
// leaves it empty. Gives no list when no edge is to its left.
function font_bridge(outline, hole) {
	const n = $kava_div_i64(outline.length, 2, "`divTrunc`", "font.kava, line 82, column 17"); if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (font.kava, line 82)");
	const m = $kava_div_i64(hole.length, 2, "`divTrunc`", "font.kava, line 83, column 17"); if (!($kava_is_i64(m))) $kava_fail("kava: type m: i64 failed (font.kava, line 83)");
	const flip = font_area2(outline) > 0 === font_area2(hole) > 0; if (!(typeof flip === "boolean")) $kava_fail("kava: type flip: boolean failed (font.kava, line 84)");
	let lead = 0; if (!($kava_is_i64(lead))) $kava_fail("kava: type lead: i64 failed (font.kava, line 85)");
	for (let k = 1; k < m; (k = $kava_i64(k + 1, "`++`", "font.kava, line 86, column 31"), k - 1)) {
		if ($kava_item(hole, ($kava_i64(2 * k, "`*`", "font.kava, line 87, column 14")), "`[]`", "font.kava, line 87, column 11") < $kava_item(hole, ($kava_i64(2 * lead, "`*`", "font.kava, line 87, column 28")), "`[]`", "font.kava, line 87, column 25")) lead = k;
	}
	const hx = $kava_item(hole, ($kava_i64(2 * lead, "`*`", "font.kava, line 89, column 28")), "`[]`", "font.kava, line 89, column 25"); if (!(typeof hx === "number")) $kava_fail("kava: type hx: number failed (font.kava, line 89)");
	const hy = $kava_item(hole, ($kava_i64($kava_i64(2 * lead, "`*`", "font.kava, line 90, column 28") + 1, "`+`", "font.kava, line 90, column 35")), "`[]`", "font.kava, line 90, column 25"); if (!(typeof hy === "number")) $kava_fail("kava: type hy: number failed (font.kava, line 90)");
	let edge = -1; if (!($kava_is_i64(edge))) $kava_fail("kava: type edge: i64 failed (font.kava, line 91)");
	let cx = -Infinity; if (!(typeof cx === "number")) $kava_fail("kava: type cx: number failed (font.kava, line 92)");
	for (let i = 0; i < n; (i = $kava_i64(i + 1, "`++`", "font.kava, line 93, column 31"), i - 1)) {
		const j = $kava_i64(i + 1, "`+`", "font.kava, line 94, column 20") === n ? 0 : $kava_i64(i + 1, "`+`", "font.kava, line 94, column 38"); if (!($kava_is_i64(j))) $kava_fail("kava: type j: i64 failed (font.kava, line 94)");
		const ax = $kava_item(outline, ($kava_i64(2 * i, "`*`", "font.kava, line 95, column 32")), "`[]`", "font.kava, line 95, column 29"); if (!(typeof ax === "number")) $kava_fail("kava: type ax: number failed (font.kava, line 95)");
		const ay = $kava_item(outline, ($kava_i64($kava_i64(2 * i, "`*`", "font.kava, line 96, column 32") + 1, "`+`", "font.kava, line 96, column 36")), "`[]`", "font.kava, line 96, column 29"); if (!(typeof ay === "number")) $kava_fail("kava: type ay: number failed (font.kava, line 96)");
		const bx = $kava_item(outline, ($kava_i64(2 * j, "`*`", "font.kava, line 97, column 32")), "`[]`", "font.kava, line 97, column 29"); if (!(typeof bx === "number")) $kava_fail("kava: type bx: number failed (font.kava, line 97)");
		const by = $kava_item(outline, ($kava_i64($kava_i64(2 * j, "`*`", "font.kava, line 98, column 32") + 1, "`+`", "font.kava, line 98, column 36")), "`[]`", "font.kava, line 98, column 29"); if (!(typeof by === "number")) $kava_fail("kava: type by: number failed (font.kava, line 98)");
		const crosses = (ay <= hy && hy < by) || (by <= hy && hy < ay); if (!(typeof crosses === "boolean")) $kava_fail("kava: type crosses: boolean failed (font.kava, line 99)");
		if (crosses) {
			const x = ax + (hy - ay) * (bx - ax) / (by - ay); if (!(typeof x === "number")) $kava_fail("kava: type x: number failed (font.kava, line 101)");
			if (x <= hx && x > cx) {
				cx = x;
				edge = i;
			}
		}
	}
	const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type out: number[] failed (font.kava, line 108)");
	if (edge < 0) { const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (font.kava, line 81)"); return result; }
	for (let i = 0; i <= edge; (i = $kava_i64(i + 1, "`++`", "font.kava, line 110, column 35"), i - 1)) { out.push($kava_item(outline, ($kava_i64(2 * i, "`*`", "font.kava, line 110, column 60")), "`[]`", "font.kava, line 110, column 57")); out.push($kava_item(outline, ($kava_i64($kava_i64(2 * i, "`*`", "font.kava, line 110, column 86") + 1, "`+`", "font.kava, line 110, column 90")), "`[]`", "font.kava, line 110, column 83")); }
	out.push(cx);
	out.push(hy);
	for (let s = 0; s <= m; (s = $kava_i64(s + 1, "`++`", "font.kava, line 113, column 32"), s - 1)) {
		const k = flip ? $kava_rem_i64(($kava_i64($kava_i64(lead + m, "`+`", "font.kava, line 114, column 31") - $kava_rem_i64(s , m, "`%`", "font.kava, line 114, column 39"), "`-`", "font.kava, line 114, column 35")) , m, "`%`", "font.kava, line 114, column 44") : $kava_rem_i64(($kava_i64(lead + s, "`+`", "font.kava, line 114, column 56")) , m, "`%`", "font.kava, line 114, column 61"); if (!($kava_is_i64(k))) $kava_fail("kava: type k: i64 failed (font.kava, line 114)");
		out.push($kava_item(hole, ($kava_i64(2 * k, "`*`", "font.kava, line 115, column 19")), "`[]`", "font.kava, line 115, column 16"));
		out.push($kava_item(hole, ($kava_i64($kava_i64(2 * k, "`*`", "font.kava, line 116, column 19") + 1, "`+`", "font.kava, line 116, column 23")), "`[]`", "font.kava, line 116, column 16"));
	}
	out.push(cx);
	out.push(hy);
	for (let i = $kava_i64(edge + 1, "`+`", "font.kava, line 120, column 25"); i < n; (i = $kava_i64(i + 1, "`++`", "font.kava, line 120, column 38"), i - 1)) { out.push($kava_item(outline, ($kava_i64(2 * i, "`*`", "font.kava, line 120, column 63")), "`[]`", "font.kava, line 120, column 60")); out.push($kava_item(outline, ($kava_i64($kava_i64(2 * i, "`*`", "font.kava, line 120, column 89") + 1, "`+`", "font.kava, line 120, column 93")), "`[]`", "font.kava, line 120, column 86")); }
	{ const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type result: number[] failed (font.kava, line 81)"); return result; }
}

function font_keep(part) {
	FONT_DATA.push(($kava_div_i64(part.length, 2, "`divTrunc`", "font.kava, line 125, column 26")));
	for (const v of part) FONT_DATA.push(v);
}

// The marks in a glyph's outlines: an outline's points follow
// FONT_OUTLINE, and a hole's, of the outline before it, FONT_HOLE (the
// grid's coordinates never reach either).
const FONT_OUTLINE = 100; if (!(typeof FONT_OUTLINE === "number")) $kava_fail("kava: type FONT_OUTLINE: number failed (font.kava, line 132)");
const FONT_HOLE = -100; if (!(typeof FONT_HOLE === "number")) $kava_fail("kava: type FONT_HOLE: number failed (font.kava, line 133)");

// One glyph from its outlines: `spec` is its width, then each outline and
// hole as its mark and its points.
function font_glyph(code, spec) {
	FONT_CODES.push(code);
	FONT_AT.push(FONT_DATA.length);
	FONT_DATA.push($kava_item(spec, (0), "`[]`", "font.kava, line 140, column 21") + FONT_GAP);
	let parts = 0; if (!(typeof parts === "number")) $kava_fail("kava: type parts: number failed (font.kava, line 141)");
	for (const v of spec) {
		if (v === FONT_OUTLINE) parts += 1;
	}
	FONT_DATA.push(parts);
	let part = []; if (!((Array.isArray(part) && part.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type part: number[] failed (font.kava, line 146)");
	let i = 1; if (!($kava_is_i64(i))) $kava_fail("kava: type i: i64 failed (font.kava, line 147)");
	while (i < spec.length) {
		let end = $kava_i64(i + 1, "`+`", "font.kava, line 149, column 20"); if (!($kava_is_i64(end))) $kava_fail("kava: type end: i64 failed (font.kava, line 149)");
		while (end < spec.length && $kava_item(spec, (end), "`[]`", "font.kava, line 150, column 35") !== FONT_OUTLINE && $kava_item(spec, (end), "`[]`", "font.kava, line 150, column 65") !== FONT_HOLE) (end = $kava_i64(end + 1, "`++`", "font.kava, line 150, column 89"), end - 1);
		const pts = font_points(spec, $kava_i64(i + 1, "`+`", "font.kava, line 151, column 45"), end); if (!((Array.isArray(pts) && pts.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type pts: number[] failed (font.kava, line 151)");
		if ($kava_rem_i64(($kava_i64($kava_i64(end - i, "`-`", "font.kava, line 152, column 12") - 1, "`-`", "font.kava, line 152, column 16")) , 2, "`%`", "font.kava, line 152, column 21") !== 0 || pts.length < 6) FONT_FAULTS.push(code);
		if ($kava_item(spec, (i), "`[]`", "font.kava, line 153, column 11") === FONT_OUTLINE) {
			if (part.length > 0) font_keep(part);
			part = pts;
		} else {
			part = font_bridge(part, pts);
			if (part.length === 0) FONT_FAULTS.push(code);
		}
		i = end;
	}
	if (part.length > 0) font_keep(part);
}

// Every glyph's outlines, on the grid (x right, y down from the cap line).
function font_outlines() {
	const O = FONT_OUTLINE; if (!(typeof O === "number")) $kava_fail("kava: type O: number failed (font.kava, line 167)");
	const H = FONT_HOLE; if (!(typeof H === "number")) $kava_fail("kava: type H: number failed (font.kava, line 168)");
	// The missing glyph: a hollow box.
	font_glyph(0, [10, O, 0, 0, 10, 0, 10, 20, 0, 20, H, 2.5, 2.5, 7.5, 2.5, 7.5, 17.5, 2.5, 17.5]);
	font_glyph(32, [4]);
	font_glyph(65, [14, O, 0, 5, 5, 0, 9, 0, 14, 5, 14, 20, 10, 20, 10, 13, 4, 13, 4, 20, 0, 20,
		H, 4, 9, 10, 9, 10, 6.7, 7.3, 4, 6.7, 4, 4, 6.7]);
	font_glyph(66, [14, O, 0, 0, 10, 0, 13, 3, 13, 7.5, 11.5, 9, 11.5, 10, 14, 12.5, 14, 15, 9, 20, 0, 20,
		H, 4, 4, 8.5, 4, 9, 4.5, 9, 7.5, 8.5, 8, 4, 8,
		H, 4, 12, 9, 12, 10, 13, 7.3, 16, 4, 16]);
	font_glyph(67, [14, O, 5, 0, 14, 0, 14, 4, 6.7, 4, 4, 6.7, 4, 13.3, 6.7, 16, 14, 16, 14, 20, 5, 20, 0, 15, 0, 5]);
	font_glyph(68, [14, O, 0, 0, 9, 0, 14, 5, 14, 15, 9, 20, 0, 20,
		H, 4, 4, 7.3, 4, 10, 6.7, 10, 13.3, 7.3, 16, 4, 16]);
	font_glyph(69, [12, O, 0, 0, 12, 0, 12, 4, 4, 4, 4, 8, 11, 8, 11, 12, 4, 12, 4, 16, 12, 16, 12, 20, 0, 20]);
	font_glyph(70, [12, O, 0, 0, 12, 0, 12, 4, 4, 4, 4, 8, 11, 8, 11, 12, 4, 12, 4, 20, 0, 20]);
	font_glyph(71, [14, O, 5, 0, 14, 0, 14, 4, 6.7, 4, 4, 6.7, 4, 13.3, 6.7, 16, 10, 16, 10, 13, 7.5, 13, 7.5, 9,
		14, 9, 14, 15, 9, 20, 5, 20, 0, 15, 0, 5]);
	font_glyph(72, [14, O, 0, 0, 4, 0, 4, 8, 10, 8, 10, 0, 14, 0, 14, 20, 10, 20, 10, 12, 4, 12, 4, 20, 0, 20]);
	font_glyph(73, [4, O, 0, 0, 4, 0, 4, 20, 0, 20]);
	font_glyph(74, [13, O, 9, 0, 13, 0, 13, 15, 8, 20, 5, 20, 0, 15, 0, 12, 4, 12, 4, 14.5, 5.5, 16, 7.5, 16, 9, 14.5]);
	font_glyph(75, [14, O, 0, 0, 4, 0, 4, 7.5, 9, 0, 13.8, 0, 7.2, 9.8, 14, 20, 9.2, 20, 4, 12.3, 4, 20, 0, 20]);
	font_glyph(76, [12, O, 0, 0, 4, 0, 4, 16, 12, 16, 12, 20, 0, 20]);
	font_glyph(77, [17, O, 0, 0, 4.5, 0, 8.5, 7, 12.5, 0, 17, 0, 17, 20, 13, 20, 13, 8, 10, 13, 7, 13, 4, 8, 4, 20, 0, 20]);
	font_glyph(78, [14, O, 0, 0, 4, 0, 10, 11, 10, 0, 14, 0, 14, 20, 10, 20, 4, 9, 4, 20, 0, 20]);
	font_glyph(79, [15, O, 5, 0, 10, 0, 15, 5, 15, 15, 10, 20, 5, 20, 0, 15, 0, 5,
		H, 6.7, 4, 8.3, 4, 11, 6.7, 11, 13.3, 8.3, 16, 6.7, 16, 4, 13.3, 4, 6.7]);
	font_glyph(80, [14, O, 0, 0, 10, 0, 14, 4, 14, 9, 11, 12, 4, 12, 4, 20, 0, 20,
		H, 4, 4, 8.5, 4, 10, 5.5, 10, 8, 4, 8]);
	font_glyph(81, [15, O, 5, 0, 10, 0, 15, 5, 15, 13, 13, 15, 15.5, 17.5, 13, 20, 11, 18, 9, 20, 5, 20, 0, 15, 0, 5,
		H, 6.7, 4, 8.3, 4, 11, 6.7, 11, 13.3, 8.3, 16, 6.7, 16, 4, 13.3, 4, 6.7]);
	font_glyph(82, [14, O, 0, 0, 10, 0, 14, 4, 14, 9, 12.5, 10.5, 14, 12, 14, 20, 10, 20, 10, 13.5, 8.5, 12, 4, 12, 4, 20, 0, 20,
		H, 4, 4, 8.5, 4, 10, 5.5, 10, 8, 4, 8]);
	font_glyph(83, [14, O, 5, 0, 14, 0, 14, 4, 5.5, 4, 4, 5.5, 4, 6.5, 5.5, 8, 9, 8, 14, 13, 14, 15, 9, 20, 0, 20,
		0, 16, 8.5, 16, 10, 14.5, 10, 13.5, 8.5, 12, 5, 12, 0, 7, 0, 5]);
	font_glyph(84, [14, O, 0, 0, 14, 0, 14, 4, 9, 4, 9, 20, 5, 20, 5, 4, 0, 4]);
	font_glyph(85, [14, O, 0, 0, 4, 0, 4, 14.5, 5.5, 16, 8.5, 16, 10, 14.5, 10, 0, 14, 0, 14, 14, 8, 20, 6, 20, 0, 14]);
	font_glyph(86, [14, O, 0, 0, 4, 0, 7, 13, 10, 0, 14, 0, 9.2, 20, 4.8, 20]);
	font_glyph(87, [20, O, 0, 0, 3.8, 0, 5.6, 12, 8.2, 0, 11.8, 0, 14.4, 12, 16.2, 0, 20, 0, 16.6, 20, 12.6, 20, 10, 9, 7.4, 20, 3.4, 20]);
	font_glyph(88, [14, O, 0, 0, 4.4, 0, 7, 5.6, 9.6, 0, 14, 0, 9.3, 10, 14, 20, 9.6, 20, 7, 14.4, 4.4, 20, 0, 20, 4.7, 10]);
	font_glyph(89, [14, O, 0, 0, 4.4, 0, 7, 6, 9.6, 0, 14, 0, 9, 11, 9, 20, 5, 20, 5, 11]);
	font_glyph(90, [13, O, 0, 0, 13, 0, 13, 4, 5, 16, 13, 16, 13, 20, 0, 20, 0, 16, 8, 4, 0, 4]);
	// The figures, each 13 wide.
	font_glyph(48, [13, O, 4.5, 0, 8.5, 0, 13, 4.5, 13, 15.5, 8.5, 20, 4.5, 20, 0, 15.5, 0, 4.5,
		H, 6.2, 4, 6.8, 4, 9, 6.2, 9, 13.8, 6.8, 16, 6.2, 16, 4, 13.8, 4, 6.2]);
	font_glyph(49, [13, O, 2.5, 3.5, 6.5, 0, 10, 0, 10, 20, 6, 20, 6, 5.5, 2.5, 7.5]);
	font_glyph(50, [13, O, 0, 0, 8.5, 0, 13, 4.5, 13, 9, 10, 12, 4, 12, 4, 16, 13, 16, 13, 20, 0, 20, 0, 11, 3, 8, 9, 8,
		9, 5.5, 7.5, 4, 0, 4]);
	font_glyph(51, [13, O, 0, 0, 8.5, 0, 13, 4.5, 13, 8.5, 11.5, 10, 13, 11.5, 13, 15.5, 8.5, 20, 0, 20, 0, 16,
		7.5, 16, 9, 14.5, 9, 13, 8, 12, 3, 12, 3, 8, 8, 8, 9, 7, 9, 5.5, 7.5, 4, 0, 4]);
	font_glyph(52, [13, O, 0, 0, 4, 0, 4, 12, 8, 12, 8, 6, 12, 6, 12, 12, 13, 12, 13, 16, 12, 16, 12, 20, 8, 20, 8, 16, 0, 16]);
	font_glyph(53, [13, O, 0, 0, 13, 0, 13, 4, 4, 4, 4, 8, 8.5, 8, 13, 12.5, 13, 15.5, 8.5, 20, 0, 20, 0, 16,
		7.5, 16, 9, 14.5, 9, 13.5, 7.5, 12, 0, 12]);
	font_glyph(54, [13, O, 4.5, 0, 13, 0, 13, 4, 6.2, 4, 4, 6.2, 4, 8, 8.5, 8, 13, 12.5, 13, 15.5, 8.5, 20, 4.5, 20, 0, 15.5, 0, 4.5,
		H, 4, 12, 7.5, 12, 9, 13.5, 9, 14.5, 7.5, 16, 5.5, 16, 4, 14.5]);
	font_glyph(55, [13, O, 0, 0, 13, 0, 13, 4.5, 7, 20, 2.7, 20, 8.6, 4, 0, 4]);
	font_glyph(56, [13, O, 4, 0, 9, 0, 12.5, 3.5, 12.5, 8.5, 11, 10, 13, 12, 13, 15.5, 8.5, 20, 4.5, 20, 0, 15.5, 0, 12, 2, 10, 0.5, 8.5, 0.5, 3.5,
		H, 4.5, 4, 8.5, 4, 8.5, 8, 4.5, 8,
		H, 4, 14.5, 4, 12, 9, 12, 9, 14.5, 7.5, 16, 5.5, 16]);
	font_glyph(57, [13, O, 8.5, 20, 0, 20, 0, 16, 6.8, 16, 9, 13.8, 9, 12, 4.5, 12, 0, 7.5, 0, 4.5, 4.5, 0, 8.5, 0, 13, 4.5, 13, 15.5,
		H, 9, 8, 5.5, 8, 4, 6.5, 4, 5.5, 5.5, 4, 7.5, 4, 9, 5.5]);
	// The punctuation the graphics print.
	font_glyph(58, [4, O, 0, 4, 4, 4, 4, 8, 0, 8, O, 0, 12, 4, 12, 4, 16, 0, 16]);
	font_glyph(39, [4, O, 0, 0, 4, 0, 3, 7, 1, 7]);
	font_glyph(43, [12, O, 4, 4, 8, 4, 8, 8, 12, 8, 12, 12, 8, 12, 8, 16, 4, 16, 4, 12, 0, 12, 0, 8, 4, 8]);
	font_glyph(45, [8, O, 0, 8, 8, 8, 8, 12, 0, 12]);
	font_glyph(8211, [11, O, 0, 8, 11, 8, 11, 12, 0, 12]);
	font_glyph(46, [4, O, 0, 16, 4, 16, 4, 20, 0, 20]);
	font_glyph(47, [9, O, 5, 0, 9, 0, 4, 20, 0, 20]);
	font_glyph(33, [4, O, 0, 0, 4, 0, 3.5, 13, 0.5, 13, O, 0, 16, 4, 16, 4, 20, 0, 20]);
	font_glyph(183, [4, O, 0, 8, 4, 8, 4, 12, 0, 12]);
}

function font_ready() {
	if (FONT_CODES.length === 0) font_outlines();
}

// The glyph for a code unit: a to z as A to Z, else the box.
function font_slot(code) {
	font_ready();
	let c = code; if (!($kava_is_i32(c))) $kava_fail("kava: type c: i32 failed (font.kava, line 246)");
	if (c >= 97 && c <= 122) c = $kava_i32(c - 32, "`-`", "font.kava, line 247, column 33");
	for (let s = 0; s < FONT_CODES.length; (s = $kava_i64(s + 1, "`++`", "font.kava, line 248, column 47"), s - 1)) {
		if ($kava_item(FONT_CODES, (s), "`[]`", "font.kava, line 249, column 17") === c) { const result = s; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (font.kava, line 244)"); return result; }
	}
	{ const result = 0; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (font.kava, line 244)"); return result; }
}

// The codes of glyphs whose holes found no outline: none when the outlines
// are right.
function font_faults() {
	font_ready();
	{ const result = FONT_FAULTS.length; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (font.kava, line 256)"); return result; }
}

// The width of the text's ink in pixels, from its first glyph's left to
// its last glyph's right, at cap height `size` with `spacing` (a fraction
// of the size) between letters; a slant adds nothing.
function font_codes_width(codes, size, spacing) {
	if (codes.length === 0) { const result = 0; if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (font.kava, line 264)"); return result; }
	let units = 0; if (!(typeof units === "number")) $kava_fail("kava: type units: number failed (font.kava, line 266)");
	for (const c of codes) units += $kava_item(FONT_DATA, ($kava_item(FONT_AT, (font_slot(c)), "`[]`", "font.kava, line 267, column 51")), "`[]`", "font.kava, line 267, column 43");
	{ const result = (units - FONT_GAP) * size / FONT_CAP + spacing * size * ($kava_i64(codes.length - 1, "`-`", "font.kava, line 268, column 87")); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (font.kava, line 264)"); return result; }
}

// The text's polygons onto `out`, its first capital's top left at (x, y).
function font_codes_draw(codes, x, y, style, out) {
	const k = style.size / FONT_CAP; if (!(typeof k === "number")) $kava_fail("kava: type k: number failed (font.kava, line 273)");
	let pen = x; if (!(typeof pen === "number")) $kava_fail("kava: type pen: number failed (font.kava, line 274)");
	for (const c of codes) {
		const at = $kava_item(FONT_AT, (font_slot(c)), "`[]`", "font.kava, line 276, column 26"); if (!($kava_is_i64(at))) $kava_fail("kava: type at: i64 failed (font.kava, line 276)");
		const parts = $kava_to_i64($kava_item(FONT_DATA, ($kava_i64(at + 1, "`+`", "font.kava, line 277, column 41")), "`[]`", "font.kava, line 277, column 37"), "font.kava, line 277, column 22"); if (!($kava_is_i64(parts))) $kava_fail("kava: type parts: i64 failed (font.kava, line 277)");
		let p = $kava_i64(at + 2, "`+`", "font.kava, line 278, column 19"); if (!($kava_is_i64(p))) $kava_fail("kava: type p: i64 failed (font.kava, line 278)");
		for (let q = 0; q < parts; (q = $kava_i64(q + 1, "`++`", "font.kava, line 279, column 36"), q - 1)) {
			const n = $kava_to_i64($kava_item(FONT_DATA, (p), "`[]`", "font.kava, line 280, column 34"), "font.kava, line 280, column 19"); if (!($kava_is_i64(n))) $kava_fail("kava: type n: i64 failed (font.kava, line 280)");
			const pts = []; if (!((Array.isArray(pts) && pts.every(($kava_item_1) => typeof $kava_item_1 === "number")))) $kava_fail("kava: type pts: number[] failed (font.kava, line 281)");
			for (let v = 0; v < n; (v = $kava_i64(v + 1, "`++`", "font.kava, line 282, column 33"), v - 1)) {
				const gx = $kava_item(FONT_DATA, ($kava_i64($kava_i64(p + 1, "`+`", "font.kava, line 283, column 36") + $kava_i64(2 * v, "`*`", "font.kava, line 283, column 44"), "`+`", "font.kava, line 283, column 40")), "`[]`", "font.kava, line 283, column 33"); if (!(typeof gx === "number")) $kava_fail("kava: type gx: number failed (font.kava, line 283)");
				const gy = $kava_item(FONT_DATA, ($kava_i64($kava_i64(p + 2, "`+`", "font.kava, line 284, column 36") + $kava_i64(2 * v, "`*`", "font.kava, line 284, column 44"), "`+`", "font.kava, line 284, column 40")), "`[]`", "font.kava, line 284, column 33"); if (!(typeof gy === "number")) $kava_fail("kava: type gy: number failed (font.kava, line 284)");
				pts.push(pen + (gx + style.slant * (FONT_CAP - gy)) * k);
				pts.push(y + gy * k);
			}
			out.push({ pts: pts, r: style.r, g: style.g, b: style.b, a: style.a, add: style.add, layer: style.layer, depth: style.depth });
			p = $kava_i64(p + ( $kava_i64(1 + $kava_i64(2 * n, "`*`", "font.kava, line 289, column 15"), "`+`", "font.kava, line 289, column 11")), "`+=`", "font.kava, line 289, column 6");
		}
		pen += $kava_item(FONT_DATA, (at), "`[]`", "font.kava, line 291, column 19") * k + style.spacing * style.size;
	}
}

// A string's UTF-16 code units, for the two above.
function font_codes(text) {
	const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type out: i32[] failed (font.kava, line 297)");
	for (let i = 0; i < text.length; (i = $kava_i64(i + 1, "`++`", "font.kava, line 298, column 41"), i - 1)) out.push($kava_to_i32(text.charCodeAt(i), "font.kava, line 298, column 54"));
	{ const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type result: i32[] failed (font.kava, line 296)"); return result; }
}

function font_width(text, size, spacing) {
	{ const result = font_codes_width(font_codes(text), size, spacing); if (!(typeof result === "number")) $kava_fail("kava: type result: number failed (font.kava, line 302)"); return result; }
}

function font_draw(text, x, y, style, out) {
	font_codes_draw(font_codes(text), x, y, style, out);
}
function $kava_fail(message) {
  throw new Error(message);
}
function $kava_is_i32(v) {
  return Number.isInteger(v) && v >= -2147483648 && v <= 2147483647
    && !Object.is(v, -0);
}
function $kava_is_i64(v) {
  return Number.isSafeInteger(v) && !Object.is(v, -0);
}
function $kava_is_record(v, keys) {
  return typeof v === "object" && v !== null && !Array.isArray(v)
    && Object.keys(v).length === keys.length
    && keys.every((k) => Object.prototype.hasOwnProperty.call(v, k));
}
function $kava_poison(message) {
  const fail = () => $kava_fail(message);
  return new Proxy({}, {
    get: fail, set: fail, has: fail, deleteProperty: fail, ownKeys: fail,
    getOwnPropertyDescriptor: fail, defineProperty: fail, getPrototypeOf: fail,
  });
}
function $kava_live(v) {
  if (v !== null && v !== undefined) { v["$kava live"]; }
  return v;
}
function $kava_lend(v, message) {
  if (v === null || (typeof v !== "object" && typeof v !== "function")) {
    return v;
  }
  const fail = () => $kava_fail(message);
  const collection = v instanceof Map || v instanceof Set;
  const writes = ["set", "add", "delete", "clear", $kava_take()];
  // A counted build calls a method by its site's key, a Symbol.
  const names = globalThis.$kava_key_names;
  const name_of = (key) => (names && names.has(key) ? names.get(key) : key);
  return new Proxy(v, {
    get(target, key) {
      const x = Reflect.get(target, key, target);
      if (collection && typeof x === "function") {
        if (writes.includes(name_of(key))) { return fail; }
        return (...args) => $kava_lend(x.apply(target, args), message);
      }
      return typeof x === "function" ? x : $kava_lend(x, message);
    },
    set: fail, defineProperty: fail, deleteProperty: fail, setPrototypeOf: fail,
  });
}
function $kava_take() {
  if ($kava_take.key === undefined) {
    const key = Symbol("kava take");
    const put = (proto, value) => Object.defineProperty(proto, key, { value });
    put(Map.prototype, function (k) {
      const v = this.get(k);
      this.delete(k);
      return v;
    });
    put(Array.prototype, function (i) { return this.splice(i, 1)[0]; });
    put(Object.prototype, function () {
      throw new Error("kava: `take` moves an item out of a Map or an Array");
    });
    $kava_take.key = key;
  }
  return $kava_take.key;
}
function $kava_trap(said, place) {
  process.stderr.write("kava: " + said + " (" + place + ")\n");
  process.exit(1);
}
function $kava_i32(v, what, place) {
  if (v >= -2147483648 && v <= 2147483647) return v + 0;
  $kava_trap("i32 overflow: " + what, place);
}
function $kava_i64(v, what, place) {
  if (v >= -9007199254740991 && v <= 9007199254740991) return v + 0;
  $kava_trap("i64 overflow: " + what, place);
}
function $kava_rem_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 remainder by zero: " + what, place);
  return a % b + 0;
}
function $kava_rem_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 remainder by zero: " + what, place);
  return a % b + 0;
}
function $kava_div_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 division by zero: " + what, place);
  return $kava_i32(Math.trunc(a / b), what, place);
}
function $kava_floor_div_i32(a, b, what, place) {
  if (b === 0) $kava_trap("i32 division by zero: " + what, place);
  return $kava_i32(Math.floor(a / b), what, place);
}
function $kava_floor_div_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 division by zero: " + what, place);
  return $kava_i64(Math.floor(a / b), what, place);
}
function $kava_pow(base, exponent, fits, named, what, place) {
  if (exponent < 0) {
    if (base === 1) return 1;
    if (base === -1) return exponent % 2 === 0 ? 1 : -1;
    $kava_trap(named + " power with a negative exponent: " + what, place);
  }
  let result = 1;
  while (exponent > 0) {
    if (exponent % 2 !== 0) result = fits(result * base, what, place);
    exponent = Math.trunc(exponent / 2);
    if (exponent > 0) base = fits(base * base, what, place);
  }
  return result + 0;
}
function $kava_pow_i32(a, b, what, place) {
  return $kava_pow(a, b, $kava_i32, "i32", what, place);
}
function $kava_pow_i64(a, b, what, place) {
  return $kava_pow(a, b, $kava_i64, "i64", what, place);
}
function $kava_wrap_i32(v) {
  return v | 0;
}
function $kava_div_i64(a, b, what, place) {
  if (b === 0) $kava_trap("i64 division by zero: " + what, place);
  return $kava_i64(Math.trunc(a / b), what, place);
}
function $kava_to_i32(v, place) {
  if (Number.isInteger(v) && v >= -2147483648 && v <= 2147483647) return v + 0;
  $kava_trap("toI32 of " + v + " traps: no i32 holds it", place);
}
function $kava_item(xs, i, what, place) {
  const inside = Number.isInteger(i) && i >= 0 && i < xs.length;
  if (inside) return xs[i];
  $kava_trap("item read outside the array: " + what, place);
}
function $kava_slot(xs, i, what, place) {
  return { set item(v) {
    if (Number.isInteger(i) && i >= 0 && i <= xs.length) { xs[i] = v; return; }
    $kava_trap("item stored outside the array: " + what, place);
  } };
}
function $kava_held(v, what, place) {
  if (v !== undefined) return v;
  $kava_trap(what.slice(1, -1) + " of a key the Map doesn't hold: " + what, place);
}
function $kava_to_i64(v, place) {
  if (Number.isSafeInteger(v)) return v + 0;
  $kava_trap("toI64 of " + v + " traps: no i64 holds it", place);
}
