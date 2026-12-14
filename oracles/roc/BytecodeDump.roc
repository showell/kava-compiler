app [main!] {
	js: "../js/roc/main.roc",
	pf: platform "../native/platform/main.roc",
}

# js-dump's twin, through BytecodeLines.roc (the module the transpiler
# writes the port's printer from), so its output can be held to js-dump's
# `.dump` oracles:
#
#   bytecode-dump <core|canvas> "<program>"
#   bytecode-dump places <core|canvas> "<program>"
#
# It prints the program's bytecode and exits 0, or its refusal's line
# `js: <why>` and exits 1, as js-dump does. With `places`, it prints the
# bytecode's places instead (BytecodePlaces.roc), or the same refusal.
#
# **IT IS BUILT FROM A COPY AT roc-js-interpreter's `kava-compiler-oracles/`**
# (scripts/refresh_vm_oracles.shale stages it there, as the middle's refresh
# stages FoundLines.roc, builds it with that repository's
# tools/roc_build.shale and takes it away), so the header's paths are
# relative to that folder.
import pf.Echo
import BytecodeLines
import BytecodePlaces

main! : List(Str) => Try({}, [Exit(I8)])
main! = |arguments| match (arguments.get(0), arguments.get(1), arguments.get(2)) {
	(Ok(library_name), Ok(src), Err(_)) if library_name == "core" or library_name == "canvas" => {
		library = if library_name == "core" { Core } else { Canvas }
		printed!(BytecodeLines.dump_of(src, library))
	}
	(Ok(mode), Ok(library_name), Ok(src)) if mode == "places" and (library_name == "core" or library_name == "canvas") => {
		library = if library_name == "core" { Core } else { Canvas }
		printed!(BytecodePlaces.places_of(src, library))
	}
	_ => {
		Echo.write!("usage: bytecode-dump [places] <core|canvas> \"<program>\"\n")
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
