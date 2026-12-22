const XS        = [];
function main()       {
  setTimeout((a) => {
    a.length = 9;
    print_line(`${XS.length}`);
  }, 0, XS);
}
main();
