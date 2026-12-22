// An integer holds no -0 (kava/LANGUAGE.md, "No -0"): an array item's.
const xs        = [3, -0];
print_line(`${xs[1]}`);
