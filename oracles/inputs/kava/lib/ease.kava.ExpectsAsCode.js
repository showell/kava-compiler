// kava/lib/ease.kava: easing curves and timing, the shares of a move that
// a scene's animation reads: clamp01, smoothstep, smootherstep, a cycle's
// time and the eased window.

                                                                              

function clamp01(t        )         { return Math.max(0, Math.min(1, t)); }
function smoothstep(t        )         { const c         = clamp01(t); return c * c * (3 - 2 * c); }
function smootherstep(t        )         { const c         = clamp01(t); return c * c * c * (c * (c * 6 - 15) + 10); }
function cycle_time(t        , every        )         { return t - every * Math.floor(t / every); }

// ── The eased window ──

// A share rising over `fade_in` from `from` and falling to 0 at `to`.
function eased_window(into        , w        )         {
	return Math.min(smoothstep((into - w.from) / w.fade_in), smoothstep((w.to - into) / w.fade_out));
}
