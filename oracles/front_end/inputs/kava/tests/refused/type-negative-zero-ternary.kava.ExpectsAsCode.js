// refused: type: an i64 has no -0: write `0` (line 6, column 19)
// An integer holds no -0 (kava/LANGUAGE.md, "No -0"): a `?:` arm's, typed
// by the other arm.
const c          = true;
const x      = 4;
print_line(`${c ? -0 : x}`);
