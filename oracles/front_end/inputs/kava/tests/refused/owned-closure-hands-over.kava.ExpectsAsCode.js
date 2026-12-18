// refused: `s` belongs to the closure that took it, which may run again: it can't be handed over there (line 4, column 28)
function main() {
      let s = "kava";
  const f = () => { return s; };
  print_line(`${f()}`);
}
main();
