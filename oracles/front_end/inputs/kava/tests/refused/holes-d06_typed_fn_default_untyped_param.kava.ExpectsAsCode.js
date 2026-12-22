const XS        = [];
function t(k     , a = XS)      {
  a.length = 9;
  return k;
}
print_line(`${t(1)}`);
print_line(`${XS.length}`);
