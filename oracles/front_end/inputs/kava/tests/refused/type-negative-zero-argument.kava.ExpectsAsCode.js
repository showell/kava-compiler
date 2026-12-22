// An integer holds no -0 (kava/LANGUAGE.md, "No -0"): an argument's.
function f(a     )      {
  return a;
}
print_line(`${f(-0)}`);
