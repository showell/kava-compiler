// An integer holds no -0 (kava/LANGUAGE.md, "No -0"): `math_min`'s literal,
// typed by its other argument.
const x      = 4;
print_line(`${math_min(x, -0)}`);
