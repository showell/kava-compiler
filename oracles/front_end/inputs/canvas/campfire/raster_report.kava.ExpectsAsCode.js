// The report raster_kava_check.shale holds to raster_kava_oracle.mjs:
// raster.kava's hand-worked cases, then two frames of campfire.kava's at 320
// by 180, one line each, the buffer's hash. The check compiles
// raster_report.program's files, campfire.kava and its libraries,
// kava/lib/raster.kava and this file, as one program.

function report()           {
	const out           = hand_cases();
	const times           = [0, 33.3];
	for (const t of times) {
		const polys         = frame(t, 320, 180);
		out.push(hashed("t=" + t + " 320x180 polygons=" + polys.length, polys, 320, 180));
	}
	return out;
}

const lines           = report();
for (const l of lines) print_line(`${l}`);
