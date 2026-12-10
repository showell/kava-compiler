// Names found by their bindings, not their spelling: the near misses of
// refused/handover-const-hidden.kava, early-call-hidden.kava,
// early-call-closure-param.kava and contract-ensures-shadowed.kava.
function keep(    text          )         {
  return toNumber(text.length);
}

// `own x` hands over the `own let x`; the block's `const x` is out of scope.
    let x           = ["a"];
{
  const x           = ["b"];
  console.log(x.length);
}
console.log(keep(    x));

// The block's `f` is called early; the top-level `f`, after `K`.
function f()         {
  return K;
}
{
  const f = ()         => 1;
  console.log(f());
}
const K         = 5;
console.log(f());

// A body that declares a name the `ensures` doesn't read.
function g(n     )                                                                    {
  {
    const m      = 1000;
    console.log(m);
  }
  return n;
}
console.log(g(4));
