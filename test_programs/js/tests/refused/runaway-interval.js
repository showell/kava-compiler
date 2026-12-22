// An interval never cleared: node runs it forever; js-vm stops it.
let n = 0;
setInterval(() => {
  ++n;
}, 5);
