// A quotient of two integers read at once by `%`, as the Nibble race's
// `divTrunc(program, place) % 4` reads it: js-to-wasm keeps the quotient an
// `i64` (wasm/roc/LowerOperators.roc, `integer_division_instructions`), so
// the `%` takes it with no double between. Each digit of a number in base 4
// by its places, at negative dividends and divisors, truncated and floored,
// and a quotient divided again; beside them a quotient of an integer by a
// fraction's variable, which stays a double.
function digits(n     , places       )         {
  let out         = "";
  for (const place of places) out = out + " " + (div_trunc(n, place) % 4);
  return out;
}
function floors(n     , d     )      {
  return (div_floor(n, d) % 3) + 10 * div_trunc(div_trunc(n, d), 2);
}
function halves(n     , d     )      {
  return div_trunc(n, d);
}
function main()       {
  const places        = [1024, 256, 64, 16, 4, 1];
  print_line(`${digits(2023, places)} ${digits(-2023, places)} ${digits(4095, places)}`);
  print_line(`${floors(17, 4)} ${floors(-17, 4)} ${floors(17, -4)} ${floors(-17, -4)} ${floors(0, 5)}`);
  print_line(`${halves(7, 2)} ${halves(-7, 2)} ${halves(9007199254740991, 3)}`);
  const d         = 2.5;
  print_line(`${math_trunc(10 / d) % 3}`);
}
main();
