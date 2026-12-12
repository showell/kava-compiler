app [main!] {
	js: "../js/roc/main.roc",
	kava: "../kava/roc/main.roc",
	pf: platform "../native/platform/main.roc",
}

# The app roc-types reads for a transpile of generated/ (docs/GATES.md, gate
# 4): it imports every module the generated layers are written from or read
# with, so one run types them all: kava's middle (as kava/roc/Kava.roc
# reaches it), the tree printer, and the VM's values and compiler with this
# repository's bytecode printer (BytecodeLines.roc), and the VM's value
# rules and machine (V3, V4), and its instructions and loop (V5: Vm). It is never built or
# run; scripts/transpile.shale copies this folder to its scratch folder,
# its header's paths made to reach the roc-js-interpreter checkout it reads,
# and runs roc-types on the copy.
import pf.Echo
import js.ArrayRules
import js.AstLines
import js.BuiltinRules
import js.Canvas
import js.CollectionRules
import js.Collector
import js.Compile
import js.Events
import js.Lexer
import js.Machine
import js.Parser
import js.StringRules
import js.TokenLines
import js.ValueRules
import js.Vm
import kava.KavaOutput
import kava.KavaOwnership
import kava.KavaOwnershipExpects
import kava.KavaReader
import kava.KavaTokens
import BytecodeLines

main! : List(Str) => Try({}, [Exit(I8)])
main! = |_arguments| {
	Echo.write!("PortTypes is read by roc-types, never run\n")
	Ok({})
}
