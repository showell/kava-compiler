// refused: type: `a < b` compares i64 and number, and an i64 becomes a number only by `to_number`, so the switch to floating-point arithmetic shows in the code: convert one (`to_number(a)`) (line 6, column 15)
// A comparison meets its sides as arithmetic does: an i64 and a number
// stay apart (kava/LANGUAGE.md, 2.2).
const a      = 1;
const b         = 2.5;
print_line(`${a < b}`);
