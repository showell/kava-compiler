// refused: `s` is spent: it was handed over at line 4 (line 5, column 17)
function main() {
      let s = "kava";
  const f = () => s.length;
  print_line(`${s.length} ${f()}`);
}
main();
