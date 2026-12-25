class C {
                
  add(k: number): void {
    this.n += k;
  }
}
const c: C = new C();
const f = c.add;
print_line(`${f}`);
