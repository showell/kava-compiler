// refused: type: `c.add` is a method of class `C`, whose `this` is typed: as a value it could be called with any other `this`: call it, `c.add(...)`, or hand on a function that does, `() => c.add()` (line 9, column 11)
class C {
                
  add(k        )       {
    this.n += k;
  }
}
const c    = new C();
const f = c.add;
print_line(`${f}`);
