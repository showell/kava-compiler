// An integer holds no -0 (kava/LANGUAGE.md, "No -0"): a `?:` arm's, typed
// by the other arm.
const c: boolean = true;
const x: i64 = 4;
print_line(`${c ? -0 : x}`);
