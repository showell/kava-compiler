// An integer holds no -0 (kava/LANGUAGE.md, "No -0"): a return's.
function f()      {
  return -0;
}
print_line(`${f()}`);
