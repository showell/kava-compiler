const XS: i64[] = [];
function main(): void {
  setTimeout((a) => {
    a.length = 9;
    print_line(`${XS.length}`);
  }, 0, XS);
}
main();
