// `math_min`, `math_max`, `math_abs` and the roundings of integers keep
// their type, and of an i32 and a number give a number (kava/LANGUAGE.md,
// 2.3). The campfire port (canvas/campfire/campfire.kava) clamped and
// rounded its i32s through `Math` (canvas/campfire/FRICTION.md).
function clamp(x: i32, low: i32, high: i32): i32 {
  return math_min(math_max(x, low), high);
}

function rounded(x: i32): i32 {
  return math_floor(x) + math_round(x) + math_trunc(x) - math_ceil(x);
}

const n: i64 = -9007199254740991;
const far: i64 = math_abs(n);
const high: i64 = math_max(n, 1);
print_line(`${clamp(15, 0, 10)} ${clamp(-3, 0, 10)} ${rounded(4)} ${far} ${high}`);
const root: number = math_sqrt(clamp(16, 0, 20));
const least: number = math_min(clamp(3, 0, 9), 2.5);
print_line(`${root} ${least}`);
