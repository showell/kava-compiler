// refused: type: `this.m`: class `C` declares no field `m`: declare it among `C`'s members: `m: <its type> = <a literal>;` (line 5, column 5)
class C {
                
  up() {
    this.m = 1;
  }
}
print_line(`${new C()}`);
