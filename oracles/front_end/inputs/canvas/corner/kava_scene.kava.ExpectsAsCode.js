// The all-KavaScript corner kick's module: canvas/corner/page.program's
// files (the math, font and scene libraries, corner.kava and
// kava/lib/raster.kava), then this file, one program (KavaScript has no includes yet), compiled by js-to-wasm with
// `exports=buffer,draw`, as canvas/campfire/kava_scene.kava is. kava.html
// loads it; kava_page_check.shale builds and checks it. wasm/README.md, "The
// browser's calling convention", is the contract: the page makes its buffer
// once with `buffer(w, h)`, at 960 by 540, and each frame calls
// `draw(t, px, w, h)` and blits the buffer, one i32 a pixel (raster.kava's
// `pack`). No polygon leaves the module.

// The page's buffer, w * h opaque black pixels, made once.
function buffer(w     , h     )              {
	return raster_black(w, h);
}

// The scene a stinger holds, kept across frames: its picture at 960 by 540
// and which one it is, the held wall time and the pixel count (-1 for
// none). Both are made by the program's own run, below the heap's mark the
// page resets each frame to (wasm/README.md), so they last.
const HELD          = raster_black(960, 540);
const HELD_AT           = [-1, -1];

// The scene the stinger holds next, once the navy band covers the screen,
// filled a slice of its polygons at a time while the first is copied back:
// its picture, its held wall time, the pixel count and the share of its
// polygons that is in (-1 for none). raster fills polygons one after
// another into the buffer, so the slices, in order, make one fill's pixels.
const NEXT          = raster_black(960, 540);
const NEXT_AT           = [-1, -1, 0];
// SLICES slices, spread over the copy-back frames from u 0.05 to 0.4: the
// first frame past each step fills the slices the stinger's u has reached
// since the last, so a slow driver's frame catches up the ones it skipped.
// A slice's frame makes the whole scene's polygons (frame_scene sorts them
// last) and fills its share, so making them is paid once a slice.
const SLICE_FROM         = 0.05;
const SLICE_TO         = 0.4;
const SLICES         = 3;

// The scene the stinger at `wall` holds once the navy covers the screen,
// while it still holds its first (corner.kava's `stinger_hold`), or -1.
function stinger_next(S      , wall        )         {
	for (let n         = 0; n < toNumber(S.replay.shots.length); n++) {
		const cut         = S.live_length + n * S.replay_length;
		const u         = (wall - cut) / S.stinger + 0.5;
		if (u >= 0 && u < STING_COVERED) return cut + 0.5 * S.stinger;
	}
	return -1;
}

// Fills NEXT with `hold`'s scene up to `share` of its polygons (all at 1),
// starting it black when it held another scene or size. The share in is
// kept, not a count, so a frame that has nothing to add makes no polygons.
function fill_next(hold        , share        , n     , w     , h     )       {
	if (NEXT_AT[0] !== hold || NEXT_AT[1] !== toNumber(n)) {
		const black        = pack(0, 0, 0, 255);
		for (let i      = 0; i < n; i++) NEXT[i] = black;
		NEXT_AT[0] = hold;
		NEXT_AT[1] = toNumber(n);
		NEXT_AT[2] = 0;
	}
	if (share <= NEXT_AT[2]) return;
	const scene            = frame_scene(hold);
	const total         = toNumber(scene.length);
	const from         = Math.ceil(NEXT_AT[2] * total);
	const upto         = share >= 1 ? total : Math.ceil(share * total);
	const part            = [];
	let k         = 0;
	for (const p of scene) {
		if (k >= from && k < upto) part.push(p);
		k++;
	}
	NEXT_AT[2] = share;
	raster(part, w, h,       NEXT);
}

// frame(t)'s polygons, on the fixed 960 by 540 picture, filled into the
// buffer, made black first, and the count of pixels blended into it. While
// a stinger plays its scene is held (corner.kava's `stinger_hold`): the
// first frame to show a held scene fills it and keeps its picture, and
// each frame after copies the picture back and fills only what lies over
// it, the bands and the graphics. Those frames also fill the next held
// scene's slices into NEXT, and the first frame under the next hold fills
// what is left of it and keeps it as the held picture. The pixels are
// frame(t)'s either way.
function draw(t        ,       px         , w     , h     )      {
	const n      = w * h;
	const wall         = timeline(THE_PLAY, t).wall;
	const hold         = stinger_hold(THE_PLAY, wall);
	if (hold >= 0 && HELD_AT[0] === hold && HELD_AT[1] === toNumber(n)) {
		for (let i      = 0; i < n; i++) px[i] = HELD[i];
		const next         = stinger_next(THE_PLAY, wall);
		const reached         = Math.floor(SLICES * (stinger_at(THE_PLAY, wall) - SLICE_FROM) / (SLICE_TO - SLICE_FROM));
		const share         = reached >= SLICES ? 1 : reached / SLICES;
		if (next >= 0 && share > 0) fill_next(next, share, n, w, h);
		return raster(frame_over(t), w, h,       px);
	}
	if (hold >= 0 && NEXT_AT[0] === hold && NEXT_AT[1] === toNumber(n)) {
		fill_next(hold, 1, n, w, h);
		for (let i      = 0; i < n; i++) {
			HELD[i] = NEXT[i];
			px[i] = NEXT[i];
		}
		HELD_AT[0] = hold;
		HELD_AT[1] = toNumber(n);
		return raster(frame_over(t), w, h,       px);
	}
	const black        = pack(0, 0, 0, 255);
	for (let i      = 0; i < n; i++) px[i] = black;
	if (hold < 0) return raster(frame(t), w, h,       px);
	const filled      = raster(frame_scene(hold), w, h,       px);
	for (let i      = 0; i < n; i++) HELD[i] = px[i];
	HELD_AT[0] = hold;
	HELD_AT[1] = toNumber(n);
	return filled + raster(frame_over(t), w, h,       px);
}

// The program's own calls of its exports, at 1 by 1: js-x86's analysis,
// which wasm reads, finds a function's kinds from its calls.
// The later calls are inside the first stinger, so its held paths are
// called too: filling the held scene, copying it back while filling the
// next one's slices, filling the rest of the next under the navy, and
// copying that back.
    let warm          = buffer(1, 1);
const warmed      = draw(0,       warm, 1, 1) + draw(31,       warm, 1, 1) + draw(31.1,       warm, 1, 1) + draw(31.22,       warm, 1, 1) + draw(31.3,       warm, 1, 1);
