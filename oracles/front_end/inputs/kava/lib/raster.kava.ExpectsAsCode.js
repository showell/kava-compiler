// kava/lib/raster.kava: canvas/campfire/raster.js in typed Kava, the scanline fill of campfire's polygons
// into an RGBA pixel buffer, held to raster.js exactly (the same FNV-1a hash
// of the buffer for the same polygons). raster.js's header states the rules
// (nonzero winding at pixel centers, top-left, 28.4 fixed point, integer
// over and additive blends); this port changes none of them.
//
// This file is the kernel alone, with no top-level code: Kava has no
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

               
                
                 
                                                                                                               

const RASTER_SUB      = 16;
const RASTER_HALF      = 8;
const RASTER_FAR         = 16777216; // 2^20 pixels, in subpixels

// a div b, rounded down, for b > 0.
function floor_div(a     , b     )                     {
	const q      = div_trunc(a, b);
	if (q * b > a) return q - 1;
	return q;
}

function ceil_div(a     , b     )                     {
	return -floor_div(-a, b);
}

// A coordinate in subpixels.
function to_sub(v        )      {
	const s         = math_round(v * 16);
	if (s > RASTER_FAR) return 16777216;
	if (s < -RASTER_FAR) return -16777216;
	return to_i64(s);
}

// The polygon's edges, five numbers each, top end first: x0, y0 (the top),
// dx, dy (> 0), the winding (+1 down, -1 up), in raster.js's order: edge i
// runs from point i to point i + 1, the last back to the first. Flat edges
// are left out.
function edge_setup(pts          )        {
	const subs        = [];
	for (const v of pts) subs.push(to_sub(v));
	    let made        = [];
	let first_x      = 0;
	let first_y      = 0;
	let ax      = 0;
	let ay      = 0;
	let bx      = 0;
	let k      = 0;
	for (const s of subs) {
		if (k % 2 === 0) {
			bx = s;
		} else {
			if (k === 1) {
				first_x = bx;
				first_y = s;
			} else {
				made = edge_push(    made, ax, ay, bx, s);
			}
			ax = bx;
			ay = s;
		}
		++k;
	}
	if (k >= 2) made = edge_push(    made, ax, ay, first_x, first_y);
	return made;
}

// `edges` with the edge from (ax, ay) to (bx, by) pushed on, handed back.
function edge_push(    edges       , ax     , ay     , bx     , by     )            {
	if (ay === by) return edges;
	if (ay < by) {
		edges.push(ax);
		edges.push(ay);
		edges.push(bx - ax);
		edges.push(by - ay);
		edges.push(1);
	} else {
		edges.push(bx);
		edges.push(by);
		edges.push(ax - bx);
		edges.push(ay - by);
		edges.push(-1);
	}
	return edges;
}

// The first pixel column whose center is at or right of where the edge
// crosses the height `yc` (subpixels): the least x with
// x * 16 + 8 >= x0 + (yc - y0) * dx / dy.
function edge_column(x0     , y0     , dx     , dy     , yc     )                      {
	return ceil_div((yc - y0) * dx + (x0 - RASTER_HALF) * dy, RASTER_SUB * dy);
}

// The row's crossings (column, winding) into the scratch `xs` and `ws`,
// sorted by column with an insertion sort (a face has a handful), and their
// count. The scratch arrays are the polygon's, reused row after row, so
// their items past the count are an earlier row's. Each edge's top and
// height are read first, as raster.js reads them, and its other three
// numbers only when it crosses the row: most of a polygon's edges miss it.
function row_crossings(edges       , yc     ,       xs       ,       ws       )      {
	let m      = 0;
	for (let k      = 0; k < edges.length; k += 5) {
		const y0      = edges[k + 1];
		const dy      = edges[k + 3];
		if (yc >= y0 && yc - y0 < dy) {
			const x      = edge_column(edges[k], y0, edges[k + 2], dy, yc);
			const w      = to_i32(edges[k + 4]);
			let at      = m;
			while (at > 0 && xs[at - 1] > x) {
				xs[at] = xs[at - 1];
				ws[at] = ws[at - 1];
				--at;
			}
			xs[at] = x;
			ws[at] = w;
			++m;
		}
	}
	return m;
}

// A pixel's four bytes as one i32, R in the low byte and A in the high one
// (`<<` wraps, so an A of 128 or more makes it negative).
function pack(r      , g      , b      , a      )        {
	return r | (g << 8) | (b << 16) | (a << 24);
}

// d + s, at most 255.
function add_clamped(d      , s      )      
                                                  
                                     
{
	const v       = d + s;
	return v > 255 ? 255 : v;
}

// v held to 0..255: a polygon's colour and alpha pass through it once, in
// `fill_polygon`, so every byte the blend computes is proved in range.
function byte_clamped(v     )                                            {
	if (v < 0) return 0;
	if (v > 255) return 255;
	return v;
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
function span_fill(      px         , w     , h     , y     , from     , to     , r      , g      , b      , alpha      , add     )     
                                                               
                                                                                                      
                    
                       
{
	const keep       = 255 - alpha;
	const sr       = r * alpha + 127;
	const sg       = g * alpha + 127;
	const sb       = b * alpha + 127;
	const sa       = 255 * alpha + 127;
	const ar       = div_trunc(sr, 255);
	const ag       = div_trunc(sg, 255);
	const ab       = div_trunc(sb, 255);
	const row      = y * w;
	if (add !== 1 && alpha === 255) {
		const solid        = pack(r, g, b, 255);
		for (let x      = from; x < to; ++x) px[row + x] = solid;
		return to - from;
	}
	for (let x      = from; x < to; ++x) {
		const d        = px[row + x];
		const dr       = d & 255;
		const dg       = (d >> 8) & 255;
		const db       = (d >> 16) & 255;
		const da       = (d >> 24) & 255;
		if (add === 1) {
			px[row + x] = pack(add_clamped(dr, ar), add_clamped(dg, ag), add_clamped(db, ab), add_clamped(da, alpha));
		} else {
			px[row + x] = pack(div_trunc(sr + dr * keep, 255), div_trunc(sg + dg * keep, 255), div_trunc(sb + db * keep, 255), div_trunc(sa + da * keep, 255));
		}
	}
	return to - from;
}

// A row of n pixels, the whole row a translucent span: the blend that reads.
                   
                                                                  
 

// One polygon, every row it covers, and the count of pixels it blended.
function fill_polygon(p      , w     , h     ,       px         )      {
	const edges        = edge_setup(p.pts);
	if (edges.length === 0) return 0;
	let top      = edges[1];
	let bottom      = top + edges[3];
	let field      = 0;
	let et      = 0;
	for (const v of edges) {
		if (field === 1) et = v;
		if (field === 3) {
			if (et < top) top = et;
			if (et + v > bottom) bottom = et + v;
		}
		field = field === 4 ? 0 : field + 1;
	}
	// Rows whose center height y * 16 + 8 is in [top, bottom).
	let y0      = ceil_div(top - RASTER_HALF, RASTER_SUB);
	let y1      = ceil_div(bottom - RASTER_HALF, RASTER_SUB);
	if (y0 < 0) y0 = 0;
	if (y1 > h) y1 = h;
	const a         = math_round(p.a * 255);
	if (a <= 0) return 0;
	const alpha       = byte_clamped(a > 255 ? 255 : to_i32(a));
	const r       = byte_clamped(to_i32(p.r));
	const g       = byte_clamped(to_i32(p.g));
	const b       = byte_clamped(to_i32(p.b));
	let filled      = 0;
	    let xs        = [];
	    let ws        = [];
	for (let y      = y0; y < y1; ++y) {
		const m      = row_crossings(edges, y * RASTER_SUB + RASTER_HALF,       xs,       ws);
		let winding      = 0;
		let from      = 0;
		for (let c      = 0; c < m; ++c) {
			const x      = xs[c];
			if (c > 0 && winding !== 0) {
				// The span clipped to the row: `span_fill` requires it.
				let x0      = from;
				if (x0 < 0) x0 = 0;
				let x1      = x;
				if (x1 > w) x1 = w;
				if (x0 < x1) filled += span_fill(      px, w, h, y, x0, x1, r, g, b, alpha, p.add);
			}
			winding += ws[c];
			from = x;
		}
	}
	return filled;
}

// Every polygon in order, painter's order being the caller's, and the count
// of pixels blended.
function raster(polys        , w     , h     ,       px         )      {
	let filled      = 0;
	for (const p of polys) filled += fill_polygon(p, w, h,       px);
	return filled;
}

// A buffer of w * h opaque black pixels.
function raster_black(w     , h     )              {
	    let px          = [];
	const black        = pack(0, 0, 0, 255);
	for (let i      = 0; i < w * h; ++i) px.push(black);
	return px;
}

// FNV-1a's step, 32 bits, as raster_check.mjs computes it: xor the byte in,
// then multiply by 16777619 mod 2^32. The xor touches the low byte alone,
// and the product is split as 2^24 + 403 so no step passes 2^53.
function fnv_step(h     , d      )                                  {
	const low      = to_i32(h % 256);
	const x      = h - to_i64(low) + to_i64(low ^ d);
	return ((x % 256) * 16777216 + x * 403) % 4294967296;
}

// FNV-1a over the buffer's bytes, R, G, B, A, pixel by pixel.
function fnv1a(px         )      {
	let h      = 2166136261;
	for (const d of px) {
		h = fnv_step(h, d & 255);
		h = fnv_step(h, (d >> 8) & 255);
		h = fnv_step(h, (d >> 16) & 255);
		h = fnv_step(h, (d >> 24) & 255);
	}
	return h;
}

// One hex digit's text, written out: wasm compiles no string method.
function hex_digit(d     )         {
	if (d < 10) return "" + d;
	if (d === 10) return "a";
	if (d === 11) return "b";
	if (d === 12) return "c";
	if (d === 13) return "d";
	if (d === 14) return "e";
	return "f";
}

function hex8(h     )         {
	let s         = "";
	let v      = h;
	for (let k      = 0; k < 8; ++k) {
		s = hex_digit(v % 16) + s;
		v = div_trunc(v, 16);
	}
	return s;
}

function unit_poly(pts          , r        , g        , b        , a        , add     )       {
	return { pts: pts, r: r, g: g, b: b, a: a, add: add, layer: 2, depth: 0 };
}

function hashed(name        , polys        , w     , h     )         {
	    let px          = raster_black(w, h);
	raster(polys, w, h,       px);
	return name + " fnv1a " + hex8(fnv1a(     px));
}

// raster_check.mjs's hand-worked cases: one line each, the buffer's hash.
function hand_cases()           {
	const out           = [];
	out.push(hashed("triangle", [unit_poly([0, 0, 8, 0, 0, 8], 255, 255, 255, 1, 0)], 16, 16));
	out.push(hashed("shared edge", [unit_poly([0, 0, 8, 0, 0, 8], 100, 100, 100, 1, 1), unit_poly([8, 0, 8, 8, 0, 8], 100, 100, 100, 1, 1)], 16, 16));
	const four         = [];
	for (let k      = 0; k < 4; ++k) {
		four.push(unit_poly([0, 0, 4, 0, 4, 4, 0, 4], 200, 100, 50, 0.5, 1));
		const n         = k === 0 ? "once" : k === 1 ? "twice" : k === 2 ? "three times" : "four times";
		out.push(hashed("additive " + n, four, 4, 4));
	}
	out.push(hashed("red over blue", [unit_poly([0, 0, 4, 0, 4, 4, 0, 4], 0, 0, 255, 1, 0), unit_poly([0, 0, 4, 0, 4, 4, 0, 4], 255, 0, 0, 0.5, 0)], 4, 4));
	out.push(hashed("clipped", [unit_poly([-10, 1, 3, 1, 3, 2, -10, 2], 255, 0, 0, 1, 0)], 4, 4));
	return out;
}
