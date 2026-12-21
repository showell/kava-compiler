// The WebAssembly module the page loads: raster.kava, then this file, one
// program, compiled by js-to-wasm with `exports=input,buffer,render`.
// wasm/README.md, "The browser's calling convention", is the contract; in
// short, the page makes its buffer once a size with `buffer(w, h)`, and
// each frame resets `heap` to just past it, calls `input(n)` for a number[]
// of n items, writes the polygons into its items, calls
// `render(stream, px, w, h)` and blits the buffer, one i32 a pixel
// (raster.kava's `pack`).
//
// The stream is the polygons in painter's order, each as 6 + k numbers:
// k (the count of coordinates, twice the points), r, g, b, a, add, then
// x0, y0, x1, y1, ... A polygon's layer and depth are the page's: the
// raster never reads them.
//
// Its own run (`_start`, under wasmtime or wasm/host.mjs) prints raster.kava's
// hand-worked cases, as raster_kava_oracle.mjs's first lines.

// A number[] of n zeros, for the page to write the stream into.
function input(n     )               {
	    let xs           = [];
	for (let i      = 0; i < n; ++i) xs.push(0);
	return xs;
}

// The stream's polygons.
function polygons_of(stream          )         {
	const polys         = [];
	let at      = 0;
	while (at < stream.length) {
		const k      = to_i64(stream[at]);
		const pts           = [];
		for (let j      = 0; j < k; ++j) pts.push(stream[at + 6 + j]);
		polys.push(unit_poly(pts, stream[at + 1], stream[at + 2], stream[at + 3], stream[at + 4], to_i32(stream[at + 5])));
		at = at + 6 + k;
	}
	return polys;
}

// The page's buffer, w * h opaque black pixels, made once a size.
function buffer(w     , h     )              {
	return raster_black(w, h);
}

// The stream's polygons filled into the buffer, made black first, and the
// count of pixels blended.
function render(stream          ,       px         , w     , h     )      {
	const black        = pack(0, 0, 0, 255);
	for (let i      = 0; i < w * h; ++i) px[i] = black;
	return raster(polygons_of(stream), w, h,       px);
}

// The program's own calls of its exports, on no polygons at 0 by 0: js-x86's
// analysis, which wasm reads, finds a function's kinds from its calls, and
// takes an uncalled function's parameters for numbers (wasm/README.md, "The
// browser's calling convention").
    let warm          = buffer(0, 0);
const warmed      = render(input(0),       warm, 0, 0);
const lines           = hand_cases();
for (const l of lines) print_line(`${l}`);
