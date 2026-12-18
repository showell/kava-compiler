// A top-level call before a later `const` is refused only when what it
// calls reads that `const`. A parameter named as another function is that
// parameter, not a call of the function: `show`'s `draw` is no `draw()`,
// which reads LIMIT. The campfire's all-KavaScript page met this, its
// `emit_draw(cam, draw, ...)` beside kava_scene.kava's `draw`.
function show(draw     )      {
  return draw + 1;
}
const SHOWN      = show(1);
const LIMIT      = 3;
function draw()      {
  return LIMIT;
}
print_line(`${SHOWN} ${draw()}`);
