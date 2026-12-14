// The all-KavaScript campfire's module: canvas/campfire/page.program's
// files (the math and scene libraries, campfire.kava and
// kava/lib/raster.kava), then this file, one program
// (KavaScript has no includes yet), compiled by js-to-wasm with
// `exports=buffer,draw`. kava.html loads it; kava_page_check.shale builds and
// checks it. wasm/README.md, "The browser's calling convention", is the
// contract: the page makes its buffer once a size with `buffer(w, h)`, and
// each frame resets `heap` to just past it, calls `draw(t, px, w, h)` and
// blits the buffer, one i32 a pixel (raster.kava's `pack`). No polygon
// leaves the module: frame(t)'s polygons are made and filled inside it.

// The page's buffer, w * h opaque black pixels, made once a size.
function buffer(w     , h     )              {
	return raster_black(w, h);
}

// frame(t, w, h)'s polygons filled into the buffer, made black first, and
// the count of pixels blended.
function draw(t        ,       px         , w     , h     )      {
	const black        = pack(0, 0, 0, 255);
	for (let i      = 0; i < w * h; i++) px[i] = black;
	return raster(frame(t, toNumber(w), toNumber(h)), w, h,       px);
}

// The program's own calls of its exports, at 1 by 1: js-x86's analysis,
// which wasm reads, finds a function's kinds from its calls (wasm/README.md,
// "The browser's calling convention").
    let warm          = buffer(1, 1);
const warmed      = draw(0,       warm, 1, 1);
