// An integer on the stack under a conversion's call stays an integer: the
// conversion's name (`divTrunc`, `divFloor`, `toI32`) takes no value, so the
// value under it isn't made a double (wasm/roc/LowerInstructions.roc,
// `operand_count`). Nibble's `step(run, divTrunc(program, place) % 4)`,
// inlined, has `run` there. Beside them, a fraction under a conversion,
// which stays a double, and `process` under an integer's sum.
function step(run     , op     )      {
  if (op === 1 && run === 0) return 4;
  if (op === 2) return run - 1;
  return run + op;
}
function walked(n     , places       )      {
  let run      = n;
  for (const place of places) run = step(run, div_trunc(n, place) % 4);
  return run;
}
function summed(a     , b     , c     )      {
  return a + div_trunc(b, c) - div_floor(b, c) * 2 + to_i64(to_i32(a));
}
function edges(big     )        {
  return [big - div_trunc(big, 2), -big + div_floor(big, 3), big - div_trunc(-big, -1)];
}
function fractions(d        , n     )         {
  return d + to_number(div_trunc(n, 3));
}
print_line(`${walked(2023, [1024, 256, 64, 16, 4, 1])} ${walked(5, [4, 1])} ${walked(0, [1])}`);
print_line(`${summed(10, 17, 4)} ${summed(-10, -17, 4)} ${summed(7, 9007199254740991, 9007199254740991)}`);
const e        = edges(9007199254740991);
const o        = edges(1);
print_line(`${e[0]} ${e[1]} ${e[2]} ${o[0]} ${o[1]} ${o[2]}`);
print_line(`${fractions(0.25, 10)} ${fractions(-1.5, -10)}`);
const seven      = 7;
print_line(`${process.argv.length > 99 ? 1 : 3 + div_trunc(seven, 2)}`);
