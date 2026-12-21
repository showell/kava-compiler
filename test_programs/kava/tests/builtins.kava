// The near misses of kava/tests/refused/type-coerce-*.kava's closures,
// unproved receivers, keys, built-ins' arguments, comparators and globals:
// each built-in called as its signature says (KavaCoercions.signature).
function f(xs: number[], n: i64, s: string, r: number[]): void {
  print_line(`${xs.slice(0, n).join("-")} ${xs.index_of(2)} ${xs.slice(n, xs.length).includes(3)}`);
  print_line(`${s.slice(1, n)} ${s.pad_start(5, "*")} ${parse_int("12", 10)} ${is_nan(1.5)}`);
  print_line(`${r?.[0]} ${xs.slice(0, xs.length).sort((a, b) => a - b).join(",")}`);
  r[0] = 7;
  xs.for_each(() => print_line("row " + xs.join(",")));
  const g: number[] = [10, 1, 9];
  const words: string[] = ["b", "a"];
  print_line(`${g.slice(0, g.length).sort((a, b) => b - a).join(",")} ${words.slice(0, words.length).sort((p, q) => (p < q ? -1 : p > q ? 1 : 0)).join("")} ${r[0]}`);
}
f([3, 1, 2], 2, "abc", [5, 6]);
