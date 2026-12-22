// Where the dots go: circles, columns and stacks. Every function writes x, y, size, alpha per dot into `out`.
(root => {
  const put = (out, i, x, y, s, a) => { out[i * 4] = x; out[i * 4 + 1] = y; out[i * 4 + 2] = s; out[i * 4 + 3] = a };
  const LOOSE = 1.32;   // a disc needs this much more area than its dots cover
  const radius = (ids, size) => { let a = 0; for (const i of ids) a += size(i) ** 2 * LOOSE; return Math.sqrt(a / Math.PI) };

  // A sunflower: the first dot in the middle, each next one further out. Returns the radius.
  function disc(ids, size, k, X, Y, out, alpha = .88) {
    let cum = 0, first = 0;
    ids.forEach((i, n) => {
      const d = size(i) * k, A = d * d * LOOSE; first ||= A;
      const r = Math.sqrt(Math.max(0, cum + A * .5 - first * .5) / Math.PI), t = n * 2.399963;
      cum += A; put(out, i, X + Math.cos(t) * r, Y + Math.sin(t) * r, d, alpha);
    });
    return Math.sqrt(cum / Math.PI);
  }

  // Circles around the biggest one, as large as the box allows. `label` is the room above each circle,
  // `w` the width of a group's label. Groups keep their order in the result.
  function bubbles(groups, size, box, out, { gap = 10, label = 34, max = 1.6 } = {}) {
    const W = box.x1 - box.x0, H = box.y1 - box.y0, asp = Math.max(.35, Math.min(2.8, W / H));
    const r = groups.map(g => radius(g.ids, size)), order = r.map((_, i) => i).sort((a, b) => r[b] - r[a]);
    const pack = k => {   // rectangles of label plus circle, so text never sits on another circle
      const done = [];
      for (const i of order) {
        const q = r[i] * k, w = Math.max(q, (groups[i].w || 0) / 2), it = { i, q, w, x: 0, y: 0 };
        const free = (x, y) => done.every(o => {
          const dx = Math.abs(x - o.x), dy = y - o.y;
          if (Math.hypot(dx, dy) < q + o.q + gap) return false;
          const above = (t, c, sx, sy) => {   // does the label over t touch circle or label c?
            const top = -t.q - label, bottom = -t.q, nx = Math.max(0, Math.abs(sx) - t.w), ny = sy < top ? top - sy : sy > bottom ? sy - bottom : 0;
            return Math.hypot(nx, ny) < c.q + 4 && c.q > 0 };
          if (above(it, o, dx, -dy) || above(o, it, dx, dy)) return false;
          return !(dx < w + o.w + 6 && Math.abs((y - q) - (o.y - o.q)) < label + 2);
        });
        for (let n = 0; ; n++) {
          const t = n * .55, s = 3.2 * Math.sqrt(n) * Math.sqrt(1 + n / 900), x = Math.cos(t) * s * Math.sqrt(asp), y = Math.sin(t) * s / Math.sqrt(asp);
          if (free(x, y) || n > 9000) { it.x = x; it.y = y; break }
        }
        done.push(it);
      }
      const e = { x0: 1e9, x1: -1e9, y0: 1e9, y1: -1e9 };
      for (const o of done) { e.x0 = Math.min(e.x0, o.x - o.w); e.x1 = Math.max(e.x1, o.x + o.w); e.y0 = Math.min(e.y0, o.y - o.q - label); e.y1 = Math.max(e.y1, o.y + o.q) }
      return { done, e, fits: e.x1 - e.x0 <= W && e.y1 - e.y0 <= H };
    };
    let lo = 0, hi = max, best = pack(max);
    if (!best.fits) { best = null; for (let n = 0; n < 11; n++) { const mid = (lo + hi) / 2, p = pack(mid); if (p.fits) { lo = mid; best = p } else hi = mid } best ??= pack(lo) } else lo = max;
    const X = (box.x0 + box.x1 - best.e.x0 - best.e.x1) / 2, Y = (box.y0 + box.y1 - best.e.y0 - best.e.y1) / 2, res = [];
    for (const o of best.done) { res[o.i] = { x: X + o.x, y: Y + o.y, r: o.q }; disc(groups[o.i].ids, size, lo, X + o.x, Y + o.y, out) }
    return res;
  }

  // One column per group, filled from the floor with the biggest dots first. Equal area means equal amount.
  function columns(groups, size, box, out, { max = 1.6 } = {}) {
    const step = (box.x1 - box.x0) / groups.length, w = step * .8, H = box.y1 - box.y0;
    const run = (ids, x0, k, write) => {
      let y = box.y1, x = 0, row = 0, line = [];
      const flush = () => { if (!line.length) return; const slack = (w - x) / 2; if (write) for (const [i, d, px] of line) put(out, i, x0 + slack + px + d / 2, y - row / 2, d, .88); y -= row; line = []; x = row = 0 };
      for (const i of ids) { const d = size(i) * k; if (x && x + d > w) flush(); line.push([i, d, x]); x += d; row = Math.max(row, d) }
      flush(); return y;
    };
    let lo = 0, hi = max;
    const high = k => Math.max(...groups.map(g => box.y1 - run(g, 0, k)));
    if (high(max) <= H) lo = max; else for (let n = 0; n < 14; n++) { const mid = (lo + hi) / 2; high(mid) <= H ? lo = mid : hi = mid }
    return groups.map((g, i) => { const x0 = box.x0 + step * i + step * .1; return { x0, x1: x0 + w, x: x0 + w / 2, top: run(g, x0, lo, true) } });
  }

  const niceUnit = v => { if (v <= 1) return 1; const p = 10 ** Math.floor(Math.log10(v)); return [1, 2, 5, 10].map(m => m * p).find(x => x >= v * .9999) };

  // Columns of equal dots, each worth `unit`. The unit is the smallest round number that the dots and the box allow.
  function stack(cols, dots, box, out, hue, ccs) {
    const step = (box.x1 - box.x0) / cols.length, w = Math.max(1, step * .8), H = box.y1 - box.y0, sum = c => c.parts.reduce((s, p) => s + p.v, 0);
    const total = cols.reduce((s, c) => s + sum(c), 0), peak = Math.max(1, ...cols.map(sum));
    let unit = 1, cell = 2, across = 1;
    for (let c = 2.4; c < 9; c += .2) {   // small dots first, bigger ones only if there are too few to fill the box
      const a = Math.max(1, Math.floor(w / c)), u = niceUnit(Math.max(total / (dots.length * .96), peak / (a * Math.floor(H / c))));
      if (c == 2.4 || u <= unit) { unit = u; cell = c; across = a } else break;
    }
    let n = 0;
    return { unit, cell, cols: cols.map((c, k) => {
      const x0 = box.x0 + step * (k + .5) - across * cell / 2; let m = 0;
      for (const p of c.parts) for (let j = Math.round(p.v / unit); j > 0 && n < dots.length; j--, m++) {
        const i = dots[n++]; put(out, i, x0 + (m % across + .5) * cell, box.y1 - (Math.floor(m / across) + .5) * cell, cell * .86, .92);
        if (hue) { hue[i * 2] = p.hue; hue[i * 2 + 1] = p.c ?? -9 }
      }
      return { x: box.x0 + step * (k + .5), top: box.y1 - Math.ceil(m / across) * cell };
    }) };
  }

  // A disc of equal dots, each worth `unit`: parts[0] is the core, parts[1] everything around it.
  function sun([a, b], dots, box, out, most = 42000) {
    const R = Math.min(box.x1 - box.x0, box.y1 - box.y0) / 2, X = (box.x0 + box.x1) / 2, Y = (box.y0 + box.y1) / 2;
    const unit = niceUnit((a + b) / Math.min(dots.length * .96, most, R * R / 2.6)), na = Math.round(a / unit), n = na + Math.round(b / unit), ids = dots.slice(0, n);
    disc(ids, () => 1, R / Math.sqrt(n * LOOSE / Math.PI), X, Y, out);
    return { unit, core: ids.slice(0, na), rest: ids.slice(na), X, Y, R };
  }

  // Points at even distances along lines.
  function along(lines, step) {
    const l = [];
    for (const line of lines) { let left = 0;
      for (let k = 1; k < line.length; k++) { const [x, y] = line[k - 1], dx = line[k][0] - x, dy = line[k][1] - y, d = Math.hypot(dx, dy); if (!d) continue;
        for (; left <= d + 1e-9; left += step) l.push([x + dx * left / d, y + dy * left / d]); left -= d } }
    return l;
  }

  // Small drawings: a page of a paper, the hexagon of an R package, a browser window. Centred on X, Y, as high as `s`.
  function icon(kind, X, Y, s, seed = 1) {
    const h = s / 2, r = k => (Math.sin(seed * 12.9898 + k * 78.233) * 43758.5453 % 1 + 1) % 1, P = (...l) => l.map(([x, y]) => [X + x * h, Y + y * h]);
    if (kind == 'paper') { const w = .74, f = .3, l = [P([-w, -1], [w - f, -1], [w, -1 + f], [w, 1], [-w, 1], [-w, -1]), P([w - f, -1], [w - f, -1 + f], [w, -1 + f]), P([-w + .2, -.66], [.1, -.66]), P([-w + .2, -.52], [-.1, -.52])];
      for (let y = -.24, k = 0; y < .86; y += .15, k++) l.push(P([-w + .2, y], [w - .2 - (k % 4 == 3 ? .3 + r(k) * .4 : r(k) * .06), y])); return l }
    if (kind == 'hex') { const ring = q => P(...Array.from({ length: 7 }, (_, k) => [Math.sin(k * Math.PI / 3) * q, -Math.cos(k * Math.PI / 3) * q])); return [ring(1), ring(.95), ring(.86)] }
    const l = [P([-1, -.72], [1, -.72], [1, .72], [-1, .72], [-1, -.72]), P([-1, -.48], [1, -.48]), P([-.9, -.6], [-.88, -.6]), P([-.8, -.6], [-.78, -.6]), P([-.7, -.6], [-.68, -.6])];
    for (let k = 0; k < 9; k++) { const x = -.78 + k * .19, t = .5 - (.12 + r(k) * .72); for (const q of [0, .04, .08]) l.push(P([x + q, .56], [x + q, t])) }
    return l;
  }

  // Scrolling from one step to the next: the scene rests around each step and flies in between.
  const hold = f => Math.min(1, Math.max(0, (f - .22) / .58));

  const api = { hold, put, disc, bubbles, columns, stack, niceUnit, radius, sun, along, icon };
  if (typeof module == 'object' && module.exports) module.exports = api; else root.Shapes = api;
})(globalThis);
