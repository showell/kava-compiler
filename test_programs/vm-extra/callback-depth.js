// holds: the 400-callback limit (Vm.max_callback_depth), not the 10,000-call
// one: each level is a call and a callback, so the stop comes at n = 200
// (js/tests/56-call-depth.js holds the 10,000).
function f(n) {
  if (n % 50 === 0) console.log(n);
  [1].forEach(() => f(n + 1));
}
f(0);
