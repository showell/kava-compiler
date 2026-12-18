// refused: `s` is spent: it was handed over at line 4 (line 5, column 17)
function main() {
      let s = "kava";
  const t = s;
  print_line(`${s} ${t}`);
}
main();
