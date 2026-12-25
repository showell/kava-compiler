// A quotient of two integers read at once by `%`, as the Nibble race's
// `divTrunc(program, place) % 4` reads it: js-to-wasm keeps the quotient an
// `i64` (wasm/roc/LowerOperators.roc, `integer_division_instructions`), so
// the `%` takes it with no double between. Each digit of a number in base 4
// by its places, at negative dividends and divisors, truncated and floored,
// and a quotient divided again; beside them a quotient of an integer by a
// fraction's variable, which stays a double.
function digits(n: i64, places: i64[]): string {
  let out: string = "";
  for (const place of places) out = out + " " + (div_trunc(n, place) % 4);
  return out;
}
function floors(n: i64, d: i64): i64 {
  return (div_floor(n, d) % 3) + 10 * div_trunc(div_trunc(n, d), 2);
}
function halves(n: i64, d: i64): i64 {
  return div_trunc(n, d);
}
function main(): void {
  const places: i64[] = [1024, 256, 64, 16, 4, 1];
  print_line(`${digits(2023, places)} ${digits(-2023, places)} ${digits(4095, places)}`);
  print_line(`${floors(17, 4)} ${floors(-17, 4)} ${floors(17, -4)} ${floors(-17, -4)} ${floors(0, 5)}`);
  print_line(`${halves(7, 2)} ${halves(-7, 2)} ${halves(9007199254740991, 3)}`);
  const d: number = 2.5;
  print_line(`${math_trunc(10 / d) % 3}`);
}
main();
