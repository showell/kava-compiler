// kava/lib/raster.kava: canvas/campfire/raster.js in typed KavaScript, the scanline fill of campfire's polygons
// into an RGBA pixel buffer, held to raster.js exactly (the same FNV-1a hash
// of the buffer for the same polygons). raster.js's header states the rules
// (nonzero winding at pixel centers, top-left, 28.4 fixed point, integer
// over and additive blends); this port changes none of them.
//
// This file is the kernel alone, with no top-level code: KavaScript has no
// includes, so each program that uses it is its sources pasted together, as
// the program's manifest lists them (canvas/campfire/*.program,
// canvas/corner/page.program). canvas/campfire/raster_kava_check.shale
// compiles raster_report.program: campfire.kava and its libraries, this
// file and raster_report.kava, so the frames' polygons come from the typed
// port's `frame(t, w, h)`; raster_kava_oracle.mjs prints the same report
// from campfire.js and raster.js. canvas/campfire/raster_wasm.kava, after
// this file, is the WebAssembly module the campfire's wasm.html loads
// (wasm/README.md, "The browser's calling convention").
// canvas/campfire/RASTER_FRICTION.md says where the types made this differ
// from raster.js:
//
// - The buffer is a `Pixel[]`, one i32 a pixel, its bytes R, G, B and A
//   from the low end (`pack`), so an ImageData's bytes are its items read
//   as unsigned 32-bit words on a little-endian machine. One item a pixel
//   is a quarter of the reads and writes of one a byte, and in wasm, where
//   every item is 8 bytes and its read and write are calls, that is most of
//   a frame's time. The hash still walks the bytes in raster.js's order.
// - The buffer is lent `inout` to each helper, which answers the count of
//   pixels it blended. It was a `Pixels` class holding the array,
//   handed in and back, since checked mode guards an array by walking every
//   item: at every call once, and still at every typed result, where a lent
//   parameter is guarded at untyped callers alone (LANGUAGE.md, section
//   2.13). wasm doesn't compile a class's declared field.
// - The scratch arrays and the pixels are read by index, `xs[at - 1]`, each
//   read trapping outside its array (LANGUAGE.md, "Index reads").
// - `edge_setup` returns the edges it made instead of filling an array it
//   was handed; `row_crossings` fills the polygon's two scratch arrays, lent
//   `inout`, and answers the count, as raster.js's does.
// - Subpixel coordinates and pixel indices are i64 (the crossing's products
//   reach 2^50); the bytes and the packed pixels are i32.
// - A span's source terms (s * A + 127, and the additive (s * A + 127)
//   div 255) are worked out once a span, not once a pixel.
// - `fill_polygon` clips each span to the row, where raster.js's
//   `span_fill` clips it, so `span_fill` can state the clip as a `requires`
//   that kava proves at its call.






const RASTER_SUB = 16; if (!($kava_is_i64(RASTER_SUB))) $kava_fail("kava: type RASTER_SUB: Sub failed (raster.kava, line 50)");
const RASTER_HALF = 8; if (!($kava_is_i64(RASTER_HALF))) $kava_fail("kava: type RASTER_HALF: Sub failed (raster.kava, line 51)");
const RASTER_FAR = 16777216; if (!(typeof RASTER_FAR === "number")) $kava_fail("kava: type RASTER_FAR: number failed (raster.kava, line 52)"); // 2^20 pixels, in subpixels

// a div b, rounded down, for b > 0.
function floor_div(a, b) {
	const q = $kava_div_i64(a, b, "`divTrunc`", "raster.kava, line 56, column 17"); if (!($kava_is_i64(q))) $kava_fail("kava: type q: i64 failed (raster.kava, line 56)");
	if ($kava_i64(q * b, "`*`", "raster.kava, line 57, column 8") > a) { const result = $kava_i64(q - 1, "`-`", "raster.kava, line 57, column 26"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 55)"); return result; }
	{ const result = q; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 55)"); return result; }
}

function ceil_div(a, b) {
	{ const result = $kava_i64(-floor_div($kava_i64(-a, "`-`", "raster.kava, line 62, column 20"), b), "`-`", "raster.kava, line 62, column 9"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 61)"); return result; }
}

// A coordinate in subpixels.
function to_sub(v) {
	const s = Math.round(v * 16); if (!(typeof s === "number")) $kava_fail("kava: type s: number failed (raster.kava, line 67)");
	if (s > RASTER_FAR) { const result = 16777216; if (!($kava_is_i64(result))) $kava_fail("kava: type result: Sub failed (raster.kava, line 66)"); return result; }
	if (s < -RASTER_FAR) { const result = -16777216; if (!($kava_is_i64(result))) $kava_fail("kava: type result: Sub failed (raster.kava, line 66)"); return result; }
	{ const result = $kava_to_i64(s, "raster.kava, line 70, column 9"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: Sub failed (raster.kava, line 66)"); return result; }
}

// The polygon's edges, five numbers each, top end first: x0, y0 (the top),
// dx, dy (> 0), the winding (+1 down, -1 up), in raster.js's order: edge i
// runs from point i to point i + 1, the last back to the first. Flat edges
// are left out.
function edge_setup(pts) {
	const subs = []; if (!((Array.isArray(subs) && subs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type subs: Sub[] failed (raster.kava, line 78)");
	for (const v of pts) subs.push(to_sub(v));
	let made = []; if (!((Array.isArray(made) && made.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type made: Sub[] failed (raster.kava, line 80)");
	let first_x = 0; if (!($kava_is_i64(first_x))) $kava_fail("kava: type first_x: Sub failed (raster.kava, line 81)");
	let first_y = 0; if (!($kava_is_i64(first_y))) $kava_fail("kava: type first_y: Sub failed (raster.kava, line 82)");
	let ax = 0; if (!($kava_is_i64(ax))) $kava_fail("kava: type ax: Sub failed (raster.kava, line 83)");
	let ay = 0; if (!($kava_is_i64(ay))) $kava_fail("kava: type ay: Sub failed (raster.kava, line 84)");
	let bx = 0; if (!($kava_is_i64(bx))) $kava_fail("kava: type bx: Sub failed (raster.kava, line 85)");
	let k = 0; if (!($kava_is_i64(k))) $kava_fail("kava: type k: i64 failed (raster.kava, line 86)");
	for (const s of subs) {
		if ($kava_rem_i64(k , 2, "`%`", "raster.kava, line 88, column 9") === 0) {
			bx = s;
		} else {
			if (k === 1) {
				first_x = bx;
				first_y = s;
			} else {
				made = edge_push(((v) => (made = $kava_poison("kava: made is spent: it was handed over (raster.kava, line 95)"), v))($kava_live(made)), ax, ay, bx, s);
			}
			ax = bx;
			ay = s;
		}
		(k = $kava_i64(k + 1, "`++`", "raster.kava, line 100, column 4"), k - 1);
	}
	if (k >= 2) made = edge_push(((v) => (made = $kava_poison("kava: made is spent: it was handed over (raster.kava, line 102)"), v))($kava_live(made)), ax, ay, first_x, first_y);
	{ const result = ((v) => (made = $kava_poison("kava: made is spent: it was handed over (raster.kava, line 103)"), v))($kava_live(made)); if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: Sub[] failed (raster.kava, line 77)"); return result; }
}

// `edges` with the edge from (ax, ay) to (bx, by) pushed on, handed back.
function edge_push(edges, ax, ay, bx, by) {
	if (ay === by) { const result = ((v) => (edges = $kava_poison("kava: edges is spent: it was handed over (raster.kava, line 108)"), v))($kava_live(edges)); if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: own Sub[] failed (raster.kava, line 107)"); return result; }
	if (ay < by) {
		$kava_live(edges).push(ax);
		$kava_live(edges).push(ay);
		$kava_live(edges).push($kava_i64(bx - ax, "`-`", "raster.kava, line 112, column 17"));
		$kava_live(edges).push($kava_i64(by - ay, "`-`", "raster.kava, line 113, column 17"));
		$kava_live(edges).push(1);
	} else {
		$kava_live(edges).push(bx);
		$kava_live(edges).push(by);
		$kava_live(edges).push($kava_i64(ax - bx, "`-`", "raster.kava, line 118, column 17"));
		$kava_live(edges).push($kava_i64(ay - by, "`-`", "raster.kava, line 119, column 17"));
		$kava_live(edges).push(-1);
	}
	{ const result = ((v) => (edges = $kava_poison("kava: edges is spent: it was handed over (raster.kava, line 122)"), v))($kava_live(edges)); if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type result: own Sub[] failed (raster.kava, line 107)"); return result; }
}

// The first pixel column whose center is at or right of where the edge
// crosses the height `yc` (subpixels): the least x with
// x * 16 + 8 >= x0 + (yc - y0) * dx / dy.
function edge_column(x0, y0, dx, dy, yc) {
	{ const result = ceil_div($kava_i64($kava_i64(($kava_i64(yc - y0, "`-`", "raster.kava, line 129, column 22")) * dx, "`*`", "raster.kava, line 129, column 28") + $kava_i64(($kava_i64(x0 - RASTER_HALF, "`-`", "raster.kava, line 129, column 39")) * dy, "`*`", "raster.kava, line 129, column 54"), "`+`", "raster.kava, line 129, column 33"), $kava_i64(RASTER_SUB * dy, "`*`", "raster.kava, line 129, column 71")); if (!($kava_is_i64(result))) $kava_fail("kava: type result: Sub failed (raster.kava, line 128)"); return result; }
}

// The row's crossings (column, winding) into the scratch `xs` and `ws`,
// sorted by column with an insertion sort (a face has a handful), and their
// count. The scratch arrays are the polygon's, reused row after row, so
// their items past the count are an earlier row's. Each edge's top and
// height are read first, as raster.js reads them, and its other three
// numbers only when it crosses the row: most of a polygon's edges miss it.
function row_crossings(edges, yc, xs, ws) {
	let m = 0; if (!($kava_is_i64(m))) $kava_fail("kava: type m: i64 failed (raster.kava, line 139)");
	for (let k = 0; k < $kava_live(edges).length; k = $kava_i64(k + ( 5), "`+=`", "raster.kava, line 140, column 43")) {
		const y0 = $kava_item($kava_live(edges), ($kava_i64(k + 1, "`+`", "raster.kava, line 141, column 27")), "`[]`", "raster.kava, line 141, column 24"); if (!($kava_is_i64(y0))) $kava_fail("kava: type y0: Sub failed (raster.kava, line 141)");
		const dy = $kava_item($kava_live(edges), ($kava_i64(k + 3, "`+`", "raster.kava, line 142, column 27")), "`[]`", "raster.kava, line 142, column 24"); if (!($kava_is_i64(dy))) $kava_fail("kava: type dy: Sub failed (raster.kava, line 142)");
		if (yc >= y0 && $kava_i64(yc - y0, "`-`", "raster.kava, line 143, column 22") < dy) {
			const x = edge_column($kava_item($kava_live(edges), (k), "`[]`", "raster.kava, line 144, column 36"), y0, $kava_item($kava_live(edges), ($kava_i64(k + 2, "`+`", "raster.kava, line 144, column 53")), "`[]`", "raster.kava, line 144, column 50"), dy, yc); if (!($kava_is_i64(x))) $kava_fail("kava: type x: Sub failed (raster.kava, line 144)");
			const w = $kava_to_i32($kava_item($kava_live(edges), ($kava_i64(k + 4, "`+`", "raster.kava, line 145, column 33")), "`[]`", "raster.kava, line 145, column 30"), "raster.kava, line 145, column 19"); if (!($kava_is_i32(w))) $kava_fail("kava: type w: i32 failed (raster.kava, line 145)");
			let at = m; if (!($kava_is_i64(at))) $kava_fail("kava: type at: i64 failed (raster.kava, line 146)");
			while (at > 0 && $kava_item(xs, ($kava_i64(at - 1, "`-`", "raster.kava, line 147, column 27")), "`[]`", "raster.kava, line 147, column 23") > x) {
				$kava_slot(xs, (at), "`[]`", "raster.kava, line 148, column 7").item = $kava_item(xs, ($kava_i64(at - 1, "`-`", "raster.kava, line 148, column 20")), "`[]`", "raster.kava, line 148, column 16");
				$kava_slot(ws, (at), "`[]`", "raster.kava, line 149, column 7").item = $kava_item(ws, ($kava_i64(at - 1, "`-`", "raster.kava, line 149, column 20")), "`[]`", "raster.kava, line 149, column 16");
				(at = $kava_i64(at - 1, "`--`", "raster.kava, line 150, column 7"), at + 1);
			}
			$kava_slot(xs, (at), "`[]`", "raster.kava, line 152, column 6").item = x;
			$kava_slot(ws, (at), "`[]`", "raster.kava, line 153, column 6").item = w;
			(m = $kava_i64(m + 1, "`++`", "raster.kava, line 154, column 5"), m - 1);
		}
	}
	{ const result = m; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 138)"); return result; }
}

// A pixel's four bytes as one i32, R in the low byte and A in the high one
// (`<<` wraps, so an A of 128 or more makes it negative).
function pack(r, g, b, a) {
	{ const result = r | (g << 8) | (b << 16) | (a << 24); if (!($kava_is_i32(result))) $kava_fail("kava: type result: Pixel failed (raster.kava, line 162)"); return result; }
}

// d + s, at most 255.
function add_clamped(d, s)


{
	const v = $kava_i32(d + s, "`+`", "raster.kava, line 171, column 20"); if (!($kava_is_i32(v))) $kava_fail("kava: type v: Byte failed (raster.kava, line 171)");
	{ const result = v > 255 ? 255 : v; if (!($kava_is_i32(result))) $kava_fail("kava: type result: Byte failed (raster.kava, line 167)"); return result; }
}

// v held to 0..255: a polygon's colour and alpha pass through it once, in
// `fill_polygon`, so every byte the blend computes is proved in range.
function byte_clamped(v) {
	if (v < 0) { const result = 0; if (!($kava_is_i32(result))) $kava_fail("kava: type result: Byte failed (raster.kava, line 177)"); return result; }
	if (v > 255) { const result = 255; if (!($kava_is_i32(result))) $kava_fail("kava: type result: Byte failed (raster.kava, line 177)"); return result; }
	{ const result = v; if (!($kava_is_i32(result))) $kava_fail("kava: type result: Byte failed (raster.kava, line 177)"); return result; }
}

// Pixels from..to-1 of row `y`, blended, and their count. The caller clips
// the span to the buffer, and the `requires` says it did: the span lies in
// the row and the row in the buffer, so no pixel's index needs a check. Over is d = (s * A + d * (255 - A) + 127) div 255; additive is
// d = min(255, d + (s * A + 127) div 255). The alpha byte's source is 255,
// so its additive term is (255 * A + 127) div 255, which is A, as raster.js
// adds it. An opaque over (A = 255, each source byte in 0..255, as the
// `requires` says) is
// (s * 255 + 127) div 255, which is s, whatever d was: the span is one
// pixel written, none read.
function span_fill(px, w, h, y, from, to, r, g, b, alpha, add)



	/* cost linear(to - from) */
{
	const keep = $kava_i32(255 - alpha, "`-`", "raster.kava, line 198, column 25"); if (!($kava_is_i32(keep))) $kava_fail("kava: type keep: Byte failed (raster.kava, line 198)");
	const sr = $kava_i32($kava_i32(r * alpha, "`*`", "raster.kava, line 199, column 21") + 127, "`+`", "raster.kava, line 199, column 29"); if (!($kava_is_i32(sr))) $kava_fail("kava: type sr: Byte failed (raster.kava, line 199)");
	const sg = $kava_i32($kava_i32(g * alpha, "`*`", "raster.kava, line 200, column 21") + 127, "`+`", "raster.kava, line 200, column 29"); if (!($kava_is_i32(sg))) $kava_fail("kava: type sg: Byte failed (raster.kava, line 200)");
	const sb = $kava_i32($kava_i32(b * alpha, "`*`", "raster.kava, line 201, column 21") + 127, "`+`", "raster.kava, line 201, column 29"); if (!($kava_is_i32(sb))) $kava_fail("kava: type sb: Byte failed (raster.kava, line 201)");
	const sa = $kava_i32($kava_i32(255 * alpha, "`*`", "raster.kava, line 202, column 23") + 127, "`+`", "raster.kava, line 202, column 31"); if (!($kava_is_i32(sa))) $kava_fail("kava: type sa: Byte failed (raster.kava, line 202)");
	const ar = $kava_div_i32(sr, 255, "`divTrunc`", "raster.kava, line 203, column 19"); if (!($kava_is_i32(ar))) $kava_fail("kava: type ar: Byte failed (raster.kava, line 203)");
	const ag = $kava_div_i32(sg, 255, "`divTrunc`", "raster.kava, line 204, column 19"); if (!($kava_is_i32(ag))) $kava_fail("kava: type ag: Byte failed (raster.kava, line 204)");
	const ab = $kava_div_i32(sb, 255, "`divTrunc`", "raster.kava, line 205, column 19"); if (!($kava_is_i32(ab))) $kava_fail("kava: type ab: Byte failed (raster.kava, line 205)");
	const row = $kava_i64(y * w, "`*`", "raster.kava, line 206, column 21"); if (!($kava_is_i64(row))) $kava_fail("kava: type row: i64 failed (raster.kava, line 206)");
	if (add !== 1 && alpha === 255) {
		const solid = pack(r, g, b, 255); if (!($kava_is_i32(solid))) $kava_fail("kava: type solid: Pixel failed (raster.kava, line 208)");
		for (let x = from; x < to; (x = $kava_i64(x + 1, "`++`", "raster.kava, line 209, column 36"), x - 1)) $kava_slot($kava_live(px), ($kava_i64(row + x, "`+`", "raster.kava, line 209, column 47")), "`[]`", "raster.kava, line 209, column 42").item = solid;
		{ const result = $kava_i64(to - from, "`-`", "raster.kava, line 210, column 13"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 192)"); return result; }
	}
	for (let x = from; x < to; (x = $kava_i64(x + 1, "`++`", "raster.kava, line 212, column 35"), x - 1)) {
		const d = $kava_item($kava_live(px), ($kava_i64(row + x, "`+`", "raster.kava, line 213, column 27")), "`[]`", "raster.kava, line 213, column 22"); if (!($kava_is_i32(d))) $kava_fail("kava: type d: Pixel failed (raster.kava, line 213)");
		const dr = d & 255; if (!($kava_is_i32(dr))) $kava_fail("kava: type dr: Byte failed (raster.kava, line 214)");
		const dg = (d >> 8) & 255; if (!($kava_is_i32(dg))) $kava_fail("kava: type dg: Byte failed (raster.kava, line 215)");
		const db = (d >> 16) & 255; if (!($kava_is_i32(db))) $kava_fail("kava: type db: Byte failed (raster.kava, line 216)");
		const da = (d >> 24) & 255; if (!($kava_is_i32(da))) $kava_fail("kava: type da: Byte failed (raster.kava, line 217)");
		if (add === 1) {
			$kava_slot($kava_live(px), ($kava_i64(row + x, "`+`", "raster.kava, line 219, column 11")), "`[]`", "raster.kava, line 219, column 6").item = pack(add_clamped(dr, ar), add_clamped(dg, ag), add_clamped(db, ab), add_clamped(da, alpha));
		} else {
			$kava_slot($kava_live(px), ($kava_i64(row + x, "`+`", "raster.kava, line 221, column 11")), "`[]`", "raster.kava, line 221, column 6").item = pack($kava_div_i32($kava_i32(sr + $kava_i32(dr * keep, "`*`", "raster.kava, line 221, column 40"), "`+`", "raster.kava, line 221, column 35"), 255, "`divTrunc`", "raster.kava, line 221, column 23"), $kava_div_i32($kava_i32(sg + $kava_i32(dg * keep, "`*`", "raster.kava, line 221, column 71"), "`+`", "raster.kava, line 221, column 66"), 255, "`divTrunc`", "raster.kava, line 221, column 54"), $kava_div_i32($kava_i32(sb + $kava_i32(db * keep, "`*`", "raster.kava, line 221, column 102"), "`+`", "raster.kava, line 221, column 97"), 255, "`divTrunc`", "raster.kava, line 221, column 85"), $kava_div_i32($kava_i32(sa + $kava_i32(da * keep, "`*`", "raster.kava, line 221, column 133"), "`+`", "raster.kava, line 221, column 128"), 255, "`divTrunc`", "raster.kava, line 221, column 116"));
		}
	}
	{ const result = $kava_i64(to - from, "`-`", "raster.kava, line 224, column 12"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 192)"); return result; }
}

// A row of n pixels, the whole row a translucent span: the blend that reads.
function $kava_size_span_fill(n) {
	return [$kava_edge_raster_black(raster_black)(n, 1), n, 1, 0, 0, n, 200, 100, 50, 128, 0];
}

// One polygon, every row it covers, and the count of pixels it blended.
function fill_polygon(p, w, h, px) {
	const edges = edge_setup(p.pts); if (!((Array.isArray(edges) && edges.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type edges: Sub[] failed (raster.kava, line 234)");
	if ($kava_live(edges).length === 0) { const result = 0; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 233)"); return result; }
	let top = $kava_item($kava_live(edges), (1), "`[]`", "raster.kava, line 236, column 22"); if (!($kava_is_i64(top))) $kava_fail("kava: type top: Sub failed (raster.kava, line 236)");
	let bottom = $kava_i64(top + $kava_item($kava_live(edges), (3), "`[]`", "raster.kava, line 237, column 31"), "`+`", "raster.kava, line 237, column 24"); if (!($kava_is_i64(bottom))) $kava_fail("kava: type bottom: Sub failed (raster.kava, line 237)");
	let field = 0; if (!($kava_is_i64(field))) $kava_fail("kava: type field: i64 failed (raster.kava, line 238)");
	let et = 0; if (!($kava_is_i64(et))) $kava_fail("kava: type et: Sub failed (raster.kava, line 239)");
	for (const v of $kava_live(edges)) {
		if (field === 1) et = v;
		if (field === 3) {
			if (et < top) top = et;
			if ($kava_i64(et + v, "`+`", "raster.kava, line 244, column 11") > bottom) bottom = $kava_i64(et + v, "`+`", "raster.kava, line 244, column 37");
		}
		field = field === 4 ? 0 : $kava_i64(field + 1, "`+`", "raster.kava, line 246, column 35");
	}
	// Rows whose center height y * 16 + 8 is in [top, bottom).
	let y0 = ceil_div($kava_i64(top - RASTER_HALF, "`-`", "raster.kava, line 249, column 29"), RASTER_SUB); if (!($kava_is_i64(y0))) $kava_fail("kava: type y0: i64 failed (raster.kava, line 249)");
	let y1 = ceil_div($kava_i64(bottom - RASTER_HALF, "`-`", "raster.kava, line 250, column 32"), RASTER_SUB); if (!($kava_is_i64(y1))) $kava_fail("kava: type y1: i64 failed (raster.kava, line 250)");
	if (y0 < 0) y0 = 0;
	if (y1 > h) y1 = h;
	const a = Math.round(p.a * 255); if (!(typeof a === "number")) $kava_fail("kava: type a: number failed (raster.kava, line 253)");
	if (a <= 0) { const result = 0; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 233)"); return result; }
	const alpha = byte_clamped(a > 255 ? 255 : $kava_to_i32(a, "raster.kava, line 255, column 51")); if (!($kava_is_i32(alpha))) $kava_fail("kava: type alpha: Byte failed (raster.kava, line 255)");
	const r = byte_clamped($kava_to_i32(p.r, "raster.kava, line 256, column 31")); if (!($kava_is_i32(r))) $kava_fail("kava: type r: Byte failed (raster.kava, line 256)");
	const g = byte_clamped($kava_to_i32(p.g, "raster.kava, line 257, column 31")); if (!($kava_is_i32(g))) $kava_fail("kava: type g: Byte failed (raster.kava, line 257)");
	const b = byte_clamped($kava_to_i32(p.b, "raster.kava, line 258, column 31")); if (!($kava_is_i32(b))) $kava_fail("kava: type b: Byte failed (raster.kava, line 258)");
	let filled = 0; if (!($kava_is_i64(filled))) $kava_fail("kava: type filled: i64 failed (raster.kava, line 259)");
	let xs = []; if (!((Array.isArray(xs) && xs.every(($kava_item_1) => $kava_is_i64($kava_item_1))))) $kava_fail("kava: type xs: Sub[] failed (raster.kava, line 260)");
	let ws = []; if (!((Array.isArray(ws) && ws.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type ws: i32[] failed (raster.kava, line 261)");
	for (let y = y0; y < y1; (y = $kava_i64(y + 1, "`++`", "raster.kava, line 262, column 33"), y - 1)) {
		const m = row_crossings($kava_live(edges), $kava_i64($kava_i64(y * RASTER_SUB, "`*`", "raster.kava, line 263, column 41") + RASTER_HALF, "`+`", "raster.kava, line 263, column 54"), xs, ws); if (!($kava_is_i64(m))) $kava_fail("kava: type m: i64 failed (raster.kava, line 263)");
		let winding = 0; if (!($kava_is_i32(winding))) $kava_fail("kava: type winding: i32 failed (raster.kava, line 264)");
		let from = 0; if (!($kava_is_i64(from))) $kava_fail("kava: type from: Sub failed (raster.kava, line 265)");
		for (let c = 0; c < m; (c = $kava_i64(c + 1, "`++`", "raster.kava, line 266, column 32"), c - 1)) {
			const x = $kava_item(xs, (c), "`[]`", "raster.kava, line 267, column 21"); if (!($kava_is_i64(x))) $kava_fail("kava: type x: Sub failed (raster.kava, line 267)");
			if (c > 0 && winding !== 0) {
				// The span clipped to the row: `span_fill` requires it.
				let x0 = from; if (!($kava_is_i64(x0))) $kava_fail("kava: type x0: Sub failed (raster.kava, line 270)");
				if (x0 < 0) x0 = 0;
				let x1 = x; if (!($kava_is_i64(x1))) $kava_fail("kava: type x1: Sub failed (raster.kava, line 272)");
				if (x1 > w) x1 = w;
				if (x0 < x1) filled = $kava_i64(filled + ( span_fill($kava_live(px), w, h, y, x0, x1, r, g, b, alpha, p.add)), "`+=`", "raster.kava, line 274, column 25");
			}
			winding = $kava_i32(winding + ( $kava_item(ws, (c), "`[]`", "raster.kava, line 276, column 17")), "`+=`", "raster.kava, line 276, column 12");
			from = x;
		}
	}
	{ const result = filled; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 233)"); return result; }
}

// Every polygon in order, painter's order being the caller's, and the count
// of pixels blended.
function raster(polys, w, h, px) {
	let filled = 0; if (!($kava_is_i64(filled))) $kava_fail("kava: type filled: i64 failed (raster.kava, line 286)");
	for (const p of polys) filled = $kava_i64(filled + ( fill_polygon(p, w, h, $kava_live(px))), "`+=`", "raster.kava, line 287, column 32");
	{ const result = filled; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 285)"); return result; }
}

// A buffer of w * h opaque black pixels.
function raster_black(w, h) {
	let px = []; if (!((Array.isArray(px) && px.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type px: Pixel[] failed (raster.kava, line 293)");
	const black = pack(0, 0, 0, 255); if (!($kava_is_i32(black))) $kava_fail("kava: type black: Pixel failed (raster.kava, line 294)");
	for (let i = 0; i < $kava_i64(w * h, "`*`", "raster.kava, line 295, column 29"); (i = $kava_i64(i + 1, "`++`", "raster.kava, line 295, column 35"), i - 1)) $kava_live(px).push(black);
	{ const result = ((v) => (px = $kava_poison("kava: px is spent: it was handed over (raster.kava, line 296)"), v))($kava_live(px)); if (!((Array.isArray(result) && result.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type result: own Pixel[] failed (raster.kava, line 292)"); return result; }
}

// FNV-1a's step, 32 bits, as raster_check.mjs computes it: xor the byte in,
// then multiply by 16777619 mod 2^32. The xor touches the low byte alone,
// and the product is split as 2^24 + 403 so no step passes 2^53.
function fnv_step(h, d) {
	const low = $kava_to_i32($kava_rem_i64(h , 256, "`%`", "raster.kava, line 303, column 27"), "raster.kava, line 303, column 19"); if (!($kava_is_i32(low))) $kava_fail("kava: type low: i32 failed (raster.kava, line 303)");
	const x = $kava_i64($kava_i64(h - (low), "`-`", "raster.kava, line 304, column 19") + (low ^ d), "`+`", "raster.kava, line 304, column 32"); if (!($kava_is_i64(x))) $kava_fail("kava: type x: i64 failed (raster.kava, line 304)");
	{ const result = $kava_rem_i64(($kava_i64($kava_i64(($kava_rem_i64(x , 256, "`%`", "raster.kava, line 305, column 13")) * 16777216, "`*`", "raster.kava, line 305, column 20") + $kava_i64(x * 403, "`*`", "raster.kava, line 305, column 35"), "`+`", "raster.kava, line 305, column 31")) , 4294967296, "`%`", "raster.kava, line 305, column 42"); if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 302)"); return result; }
}

// FNV-1a over the buffer's bytes, R, G, B, A, pixel by pixel.
function fnv1a(px) {
	let h = 2166136261; if (!($kava_is_i64(h))) $kava_fail("kava: type h: i64 failed (raster.kava, line 310)");
	for (const d of $kava_live(px)) {
		h = fnv_step(h, d & 255);
		h = fnv_step(h, (d >> 8) & 255);
		h = fnv_step(h, (d >> 16) & 255);
		h = fnv_step(h, (d >> 24) & 255);
	}
	{ const result = h; if (!($kava_is_i64(result))) $kava_fail("kava: type result: i64 failed (raster.kava, line 309)"); return result; }
}

// One hex digit's text, written out: wasm compiles no string method.
function hex_digit(d) {
	if (d < 10) { const result = "" + d; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 321)"); return result; }
	if (d === 10) { const result = "a"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 321)"); return result; }
	if (d === 11) { const result = "b"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 321)"); return result; }
	if (d === 12) { const result = "c"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 321)"); return result; }
	if (d === 13) { const result = "d"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 321)"); return result; }
	if (d === 14) { const result = "e"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 321)"); return result; }
	{ const result = "f"; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 321)"); return result; }
}

function hex8(h) {
	let s = ""; if (!(typeof s === "string")) $kava_fail("kava: type s: string failed (raster.kava, line 332)");
	let v = h; if (!($kava_is_i64(v))) $kava_fail("kava: type v: i64 failed (raster.kava, line 333)");
	for (let k = 0; k < 8; (k = $kava_i32(k + 1, "`++`", "raster.kava, line 334, column 31"), k - 1)) {
		s = hex_digit($kava_rem_i64(v , 16, "`%`", "raster.kava, line 335, column 19")) + s;
		v = $kava_div_i64(v, 16, "`divTrunc`", "raster.kava, line 336, column 7");
	}
	{ const result = s; if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 331)"); return result; }
}

function unit_poly(pts, r, g, b, a, add) {
	{ const result = { pts: pts, r: r, g: g, b: b, a: a, add: add, layer: 2, depth: 0 }; if (!(($kava_is_record(result, ["pts", "r", "g", "b", "a", "add", "layer", "depth"]) && (Array.isArray(result.pts) && result.pts.every(($kava_item_1) => typeof $kava_item_1 === "number")) && typeof result.r === "number" && typeof result.g === "number" && typeof result.b === "number" && typeof result.a === "number" && $kava_is_i32(result.add) && $kava_is_i32(result.layer) && typeof result.depth === "number"))) $kava_fail("kava: type result: Poly failed (raster.kava, line 341)"); return result; }
}

function hashed(name, polys, w, h) {
	let px = raster_black(w, h); if (!((Array.isArray(px) && px.every(($kava_item_1) => $kava_is_i32($kava_item_1))))) $kava_fail("kava: type px: Pixel[] failed (raster.kava, line 346)");
	raster(polys, w, h, $kava_live(px));
	{ const result = name + " fnv1a " + hex8(fnv1a($kava_lend($kava_live(px), "kava: lent px failed: it was written (raster.kava, line 348)"))); if (!(typeof result === "string")) $kava_fail("kava: type result: string failed (raster.kava, line 345)"); return result; }
}

// raster_check.mjs's hand-worked cases: one line each, the buffer's hash.
function hand_cases() {
	const out = []; if (!((Array.isArray(out) && out.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type out: string[] failed (raster.kava, line 353)");
	out.push(hashed("triangle", [unit_poly([0, 0, 8, 0, 0, 8], 255, 255, 255, 1, 0)], 16, 16));
	out.push(hashed("shared edge", [unit_poly([0, 0, 8, 0, 0, 8], 100, 100, 100, 1, 1), unit_poly([8, 0, 8, 8, 0, 8], 100, 100, 100, 1, 1)], 16, 16));
	const four = []; if (!((Array.isArray(four) && four.every(($kava_item_1) => ($kava_is_record($kava_item_1, ["pts", "r", "g", "b", "a", "add", "layer", "depth"]) && (Array.isArray($kava_item_1.pts) && $kava_item_1.pts.every(($kava_item_2) => typeof $kava_item_2 === "number")) && typeof $kava_item_1.r === "number" && typeof $kava_item_1.g === "number" && typeof $kava_item_1.b === "number" && typeof $kava_item_1.a === "number" && $kava_is_i32($kava_item_1.add) && $kava_is_i32($kava_item_1.layer) && typeof $kava_item_1.depth === "number"))))) $kava_fail("kava: type four: Poly[] failed (raster.kava, line 356)");
	for (let k = 0; k < 4; (k = $kava_i32(k + 1, "`++`", "raster.kava, line 357, column 31"), k - 1)) {
		four.push(unit_poly([0, 0, 4, 0, 4, 4, 0, 4], 200, 100, 50, 0.5, 1));
		const n = k === 0 ? "once" : k === 1 ? "twice" : k === 2 ? "three times" : "four times"; if (!(typeof n === "string")) $kava_fail("kava: type n: string failed (raster.kava, line 359)");
		out.push(hashed("additive " + n, four, 4, 4));
	}
	out.push(hashed("red over blue", [unit_poly([0, 0, 4, 0, 4, 4, 0, 4], 0, 0, 255, 1, 0), unit_poly([0, 0, 4, 0, 4, 4, 0, 4], 255, 0, 0, 0.5, 0)], 4, 4));
	out.push(hashed("clipped", [unit_poly([-10, 1, 3, 1, 3, 2, -10, 2], 255, 0, 0, 1, 0)], 4, 4));
	{ const result = out; if (!((Array.isArray(result) && result.every(($kava_item_1) => typeof $kava_item_1 === "string")))) $kava_fail("kava: type result: string[] failed (raster.kava, line 352)"); return result; }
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
function $kava_edge_raster_black(f) {
  return (...$kava_a) => { if (!($kava_is_i64($kava_a[0]))) $kava_fail("kava: type w: i64 failed (raster.kava, line 292)"); if (!($kava_is_i64($kava_a[1]))) $kava_fail("kava: type h: i64 failed (raster.kava, line 292)"); return f(...$kava_a); };
}
