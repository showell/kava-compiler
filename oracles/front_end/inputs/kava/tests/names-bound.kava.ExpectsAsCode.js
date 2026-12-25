// Names found by their bindings, not their spelling: the near misses of
// refused/handover-const-hidden.kava, early-call-hidden.kava,
// early-call-closure-param.kava and contract-ensures-shadowed.kava.
function keep(own text: string[]): number {
  return to_number(text.length);
}

// `own x` hands over the `own let x`; the block's `const x` is out of scope.
own let x: string[] = ["a"];
{
  const x: string[] = ["b"];
  print_line(`${x.length}`);
}
print_line(`${keep(    x)}`);

// The block's `f` is called early; the top-level `f`, after `K`.
function f(): number {
  return K;
}
{
  const f = (): number => 1;
  print_line(`${f()}`);
}
const K: number = 5;
print_line(`${f()}`);

// A body that declares a name the `ensures` doesn't read.
function g(n: i32): i32                                                               {
  {
    const m: i32 = 1000;
    print_line(`${m}`);
  }
  return n;
}
print_line(`${g(4)}`);
