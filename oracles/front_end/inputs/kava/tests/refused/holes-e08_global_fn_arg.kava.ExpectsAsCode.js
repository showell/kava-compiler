// refused: type: `setTimeout`: timers run only in the playground, not in typed Kava: run the work in order (a loop) instead (line 3, column 11)
const XS        = [];
setTimeout((a) => {
  a.length = 9;
  print_line(`${XS.length}`);
}, 0, XS);
