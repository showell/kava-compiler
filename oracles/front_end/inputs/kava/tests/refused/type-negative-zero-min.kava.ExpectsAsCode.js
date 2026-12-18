// refused: type: an i64 has no -0: write `0` (line 5, column 27)
// An integer holds no -0 (kava/LANGUAGE.md, "No -0"): `Math.min`'s literal,
// typed by its other argument.
const x      = 4;
print_line(`${Math.min(x, -0)}`);
