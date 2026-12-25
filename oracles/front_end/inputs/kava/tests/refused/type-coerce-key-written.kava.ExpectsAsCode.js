// The key's coercion on a written key, on an object: a typed array's
// store at such a key is R2's refusal (refused/holes-p48_unknown_key_store.kava).
function f(ks: number[]): void {
  const o = { a: 1 };
  o[ks] = 9;
}
f([1]);
