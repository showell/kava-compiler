app [main!] {
	js: "../js/roc/main.roc",
	pf: platform "../native/platform/main.roc",
}

# The places oracle's printer: a program's bytecode places
# (BytecodePlaces.roc), held by checks/compare_places.ml:
#
#   places-dump <core|canvas> "<program>"
#
# It prints the places and exits 0, or the parser's or the compiler's
# refusal, `js: <why>`, and exits 1; the refresh writes a places oracle only
# for an input that compiles.
#
# **IT IS BUILT FROM A COPY AT roc-js-interpreter's `kava-compiler-oracles/`**
# (scripts/refresh_vm_oracles.shale stages it there, as the middle's refresh
# stages FoundLines.roc, builds it with that repository's
# tools/roc_build.shale and takes it away), so the header's paths are
# relative to that folder.
import pf.Echo
import BytecodePlaces

main! : List(Str) => Try({}, [Exit(I8)])
main! = |arguments| match (arguments.get(0), arguments.get(1), arguments.get(2)) {
	(Ok(library_name), Ok(src), Err(_)) if library_name == "core" or library_name == "canvas" => {
		library = if library_name == "core" { Core } else { Canvas }
		printed!(BytecodePlaces.places_of(src, library))
	}
	_ => {
		Echo.write!("usage: places-dump <core|canvas> \"<program>\"\n")
		Err(Exit(2))
	}
}

## The text, exit 0; or the refusal's line, exit 1.
printed! : Try(Str, Str) => Try({}, [Exit(I8)])
printed! = |result| match result {
	Ok(text) => {
		Echo.write!(text)
		Ok({})
	}
	Err(refusal) => {
		Echo.write!(refusal)
		Err(Exit(1))
	}
}
