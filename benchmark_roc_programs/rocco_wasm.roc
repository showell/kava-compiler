app [race_bytes] { pf: platform "wasm_platform/main.roc" }

# The rocco race in Roc as a WebAssembly module, on the Roc wasm races'
# platform: roc-js-interpreter's benchmark_roc_programs/rocco.roc (copied
# 2026-12-17 from 13fc2eb6), its definitions byte for byte and its `main!`
# made `race_bytes`, with RoccoVector.roc, RoccoRotation.roc and
# RoccoPose.roc beside it, copied byte for byte. Its host reads ROUNDS, NODES
# and POINTS from the module's WASI arguments, so nothing of the race is
# known when Roc compiles it, and writes the two lines this answers to
# stdout, as rocco.roc echoes them. `size_given`, which read the sizes from
# `main!`'s strings, is the host's work here. benchmark_races/rocco/README.md
# has the race and its fair-fight audit.
#
# The original's header: a frame's 3D math from Rocco, in F64.
# RoccoVector.roc, RoccoRotation.roc and RoccoPose.roc are Rocco's own
# packages/linalg/ files (Vec3, Quat, Pose at b1194ae) in F64, restyled to
# roc-js-interpreter's lints with every expression kept. This file is the
# scene and the frame, written as rocco.js writes them, its loops as `var`
# and `while` so their shapes match. `normalized_turn` is the one routine
# that isn't Rocco's, as in the JS.

import RoccoVector
import RoccoRotation
import RoccoPose

## The Park-Miller generator's modulus: every product is below 2^46.
modulus : U64
modulus = 2147483647

## The generator's next seed, as rocco.js's `nextSeed`.
next_seed : U64 -> U64
next_seed = |seed| (seed * 16807) % modulus

## A seed as a number from -1 up to 1, as rocco.js's `unitOf`.
unit_of : U64 -> F64
unit_of = |seed| seed.to_f64() / 1073741823.5 - 1.0

## Not Rocco's: RoccoVector.normalize's shape over a quaternion's four components.
normalized_turn : RoccoRotation.Rotation -> RoccoRotation.Rotation
normalized_turn = |turn| {
	length = (turn.x * turn.x + turn.y * turn.y + turn.z * turn.z + turn.w * turn.w).sqrt()
	if length == 0.0 {
		RoccoRotation.identity
	} else {
		{
			x: turn.x / length,
			y: turn.y / length,
			z: turn.z / length,
			w: turn.w / length,
		}
	}
}

## The scene's four lists: each node's local pose, its spin and its axis, and
## every point.
Scene : {
	locals : List(RoccoPose.Pose),
	spins : List(RoccoRotation.Rotation),
	axes : List(RoccoVector.Vector),
	points : List(RoccoVector.Vector),
}

item_at : List(a), U64 -> a
item_at = |items, place|
	match items.get(place) {
		Ok(item) => item
		Err(_) => crash "no item at ${place.to_str()}"
	}

## `poses` with `pose` at `place`, which must be there.
pose_set : List(RoccoPose.Pose), { place : U64, pose : RoccoPose.Pose } -> List(RoccoPose.Pose)
pose_set = |poses, { place, pose }|
	match poses.set(place, pose) {
		Ok(written) => written
		Err(OutOfBounds) => crash "no item at ${place.to_str()} to set"
	}

## The next `count` numbers of the generator from `seed`, and the seed after.
draws : U64, U64 -> { numbers : List(F64), seed : U64 }
draws = |seed, count| {
	var $seed = seed
	var $numbers = List.with_capacity(count)
	var $k = 0
	while $k < count {
		$seed = next_seed($seed)
		$numbers = $numbers.append(unit_of($seed))
		$k = $k + 1
	}
	{ numbers: $numbers, seed: $seed }
}

vector_at : List(F64), U64 -> RoccoVector.Vector
vector_at = |numbers, place| {
	x: item_at(numbers, place),
	y: item_at(numbers, place + 1),
	z: item_at(numbers, place + 2),
}

scene : U64, U64 -> Scene
scene = |nodes, points| {
	var $seed = 20261128
	var $locals = []
	var $spins = []
	var $axes = []
	var $points = []
	var $i = 0
	while $i < nodes {
		drawn = draws($seed, 15)
		$seed = drawn.seed
		numbers = drawn.numbers
		position = vector_at(numbers, 0)
		from = RoccoVector.normalize(vector_at(numbers, 3))
		to = RoccoVector.normalize(vector_at(numbers, 6))
		$locals = $locals.append({ position, rotation: RoccoRotation.between(from, to) })
		nudge = RoccoVector.scale(vector_at(numbers, 9), 0.05)
		nudged = RoccoVector.normalize(RoccoVector.add(to, nudge))
		$spins = $spins.append(RoccoRotation.between(to, nudged))
		$axes = $axes.append(RoccoVector.normalize(vector_at(numbers, 12)))
		$i = $i + 1
	}
	var $j = 0
	while $j < points {
		drawn = draws($seed, 3)
		$seed = drawn.seed
		$points = $points.append(vector_at(drawn.numbers, 0))
		$j = $j + 1
	}
	{
		locals: $locals,
		spins: $spins,
		axes: $axes,
		points: $points,
	}
}

## What a frame changes: the local and world poses, and what it adds to the
## checksum.
Frame : {
	locals : List(RoccoPose.Pose),
	worlds : List(RoccoPose.Pose),
	sum : F64,
}

## What a frame only reads: the scene's lists and the two sizes.
Fixed : {
	given : Scene,
	nodes : U64,
	points : U64,
}

## One frame: the locals turned, the world poses composed, and what the round
## adds to the checksum. The locals and worlds go in and out on their own, not
## inside the scene, so each is the one reference to its list and `set`
## writes it in place; the scene's lists are only read. The sum given is not
## read: each frame's sum starts at 0, as rocco.js's does.
frame : Frame, Fixed -> Frame
frame = |{ locals, worlds, .. }, { given, nodes, points }| {
	var $sum = 0.0
	var $locals = locals
	var $worlds = worlds
	var $i = 0
	while $i < nodes {
		local = item_at($locals, $i)
		turned = normalized_turn(RoccoRotation.multiply(local.rotation, item_at(given.spins, $i)))
		$locals = pose_set(
			$locals,
			{ place: $i, pose: { position: local.position, rotation: turned } },
		)
		$i = $i + 1
	}
	$worlds = pose_set($worlds, { place: 0, pose: item_at($locals, 0) })
	$i = 1
	while $i < nodes {
		composed = RoccoPose.compose(item_at($worlds, ($i - 1) // 2), item_at($locals, $i))
		$worlds = pose_set($worlds, { place: $i, pose: composed })
		$i = $i + 1
	}
	$i = 0
	while $i < nodes {
		world = item_at($worlds, $i)
		turn = RoccoRotation.between(
			RoccoVector.normalize(world.position),
			RoccoRotation.rotate(item_at(given.axes, $i), world.rotation),
		)
		$sum = $sum + turn.x + turn.y + turn.z + turn.w
		$i = $i + 1
	}
	var $j = 0
	while $j < points {
		world = item_at($worlds, $j % nodes)
		moved = RoccoVector.add(
			world.position,
			RoccoRotation.rotate(item_at(given.points, $j), world.rotation),
		)
		$sum = $sum + moved.x + moved.y + moved.z
		$j = $j + 1
	}
	{
		locals: $locals,
		worlds: $worlds,
		sum: $sum,
	}
}

## The race's two lines, each ending in a newline, as the bytes the host
## writes. The numbers are ROUNDS, NODES and POINTS, each at least 1; the
## loop is rocco.roc's `main!`, each `echo!` a line.
race_bytes : List(U64) -> List(U8)
race_bytes = |numbers| {
	{ rounds, nodes, points } = match numbers {
		[given_rounds, given_nodes, given_points] if given_rounds >= 1 and given_nodes >= 1 and given_points >= 1 =>
			{ rounds: given_rounds, nodes: given_nodes, points: given_points }
		_ => crash "usage: rocco ROUNDS NODES POINTS, each at least 1"
	}
	made = scene(nodes, points)
	var $locals = made.locals
	var $worlds = made.locals
	var $sum = 0.0
	var $r = 0
	while $r < rounds {
		framed = frame(
			{
				locals: $locals,
				worlds: $worlds,
				sum: 0.0,
			},
			{ given: made, nodes, points },
		)
		$locals = framed.locals
		$worlds = framed.worlds
		$sum = $sum + framed.sum
		$r = $r + 1
	}
	# Truncated toward zero, as the JS's Math.trunc: far below 2^53 here.
	checksum = ($sum * 1000000.0).to_i64_wrap()
	first = "${rounds.to_str()} rounds of ${nodes.to_str()} nodes and ${points.to_str()} points\n"
	second = "checksum ${checksum.to_str()}\n"
	"${first}${second}".to_utf8()
}
