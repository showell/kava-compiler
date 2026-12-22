// A `Math` member with no argument (JavaScript's NaN) is refused, in a
// program with no types too: x86/tests/builtins.kava and fround.kava
// dropped theirs.
print_line(`${math_floor()} ${math_fround()}`);
