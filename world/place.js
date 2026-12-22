// Finds room for the globe between the texts on the stage.
(root => {
  // The circle nearest to `want` {x, y, r} that stays inside W x H and off `boxes`
  // [left, top, right, bottom]. It gives up size only when moving does not help.
  function clearCircle(W, H, boxes, want) {
    const room = (x, y) => Math.min(want.r, x, y, W - x, H - y,
      ...boxes.map(([a, b, c, d]) => Math.hypot(Math.max(a - x, 0, x - c), Math.max(b - y, 0, y - d))));
    let best = { x: want.x, y: want.y, r: room(want.x, want.y) }, score = best.r;
    if (best.r >= want.r) return best;
    for (let x = 0; x <= W; x += 6) for (let y = 0; y <= H; y += 6) {
      const r = room(x, y), s = r - .12 * Math.hypot(x - want.x, y - want.y);
      if (s > score) { score = s; best = { x, y, r }; }
    }
    return { ...best, r: Math.max(40, best.r) };
  }
  const api = { clearCircle };
  if (typeof module == 'object' && module.exports) module.exports = api; else root.Place = api;
})(globalThis);
