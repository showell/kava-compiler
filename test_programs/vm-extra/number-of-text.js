// holds: Number of a string, as JavaScript's StringToNumber: decimal
// integers and fractions, signs, exponents, -0, rounding past 2^53, white
// space and line terminators trimmed (U+00A0, U+3000, U+FEFF, U+2028
// among them), "" and white space alone as 0, Infinity signed, hex, octal
// and binary integers (unsigned only), and junk as NaN; Number of a
// number, a boolean, null and undefined, and with no argument; Number's
// own members beside its call; and a loop summing numbers read from text.
console.log(Number("12"), Number("-7"), Number("+3"), Number("0"), Number("-0"), Number("00012"));
console.log(Number("3.25"), Number("-0.5"), Number(".5"), Number("5."), Number("+.5e1"), Number("0.1"));
console.log(Number("1e3"), Number("2E-7"), Number("1e+2"), Number("1e400"), Number("-1e400"), Number("1e-400"));
console.log(Number("9007199254740993"), Number("123456789012345678901234567890"), Number("0.30000000000000004"));
console.log(Number(""), Number("   "), Number(" \n42\t "), Number("  1.5 　"), Number("﻿7 "), Number("\r\v\f8"));
console.log(Number("Infinity"), Number("-Infinity"), Number("+Infinity"), Number("infinity"), Number("Infinityx"));
console.log(Number("0x1F"), Number("0X1f"), Number("0o17"), Number("0O777"), Number("0b101"), Number("0B11"));
console.log(Number("0x20000000000001"), Number("0x20000000000003"), Number("0b111111111111111111111111111111111111111111111111111111"));
console.log(Number("-0x10"), Number("+0b1"), Number("0x"), Number("0x1g"), Number("0b2"), Number("0o8"));
console.log(Number("12px"), Number("1_000"), Number("1,000"), Number("1 2"), Number("."), Number("e5"), Number("1e"), Number("1e+"), Number("--1"), Number("NaN"));
console.log(Number(4.5), Number(-0), Number(true), Number(false), Number(null), Number(undefined), Number());
console.log(typeof Number, Number.isInteger(Number("7")), Number.isInteger(Number("7.5")), Number.MAX_SAFE_INTEGER);
const parts = "10 20.5 -3 x 4e1".split(" ");
let total = 0;
let bad = 0;
for (let i = 0; i < parts.length; ++i) {
  const n = Number(parts[i]);
  if (n !== n) ++bad; else total += n;
}
console.log(total, bad);
