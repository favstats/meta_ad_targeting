import test from 'node:test'; import assert from 'node:assert/strict'; import { createRequire } from 'node:module';
const { disc, bubbles, columns, stack, niceUnit, hold, along, icon, sun } = createRequire(import.meta.url)('../dashboard/shapes.js');
const box = { x0: 100, y0: 50, x1: 900, y1: 600 };
const read = (o, i) => [o[i * 4], o[i * 4 + 1], o[i * 4 + 2]];

test('a disc keeps its dots inside the radius its area asks for', () => {
  const out = new Float32Array(400 * 4), ids = Array.from({ length: 400 }, (_, i) => i), r = disc(ids, () => 4, 1, 300, 300, out);
  for (const i of ids) { const [x, y] = read(out, i); assert.ok(Math.hypot(x - 300, y - 300) <= r + 4) }
});
test('bubbles fill the box, stay in it and do not overlap', () => {
  for (const b of [box, { x0: 10, y0: 10, x1: 365, y1: 390 }]) {
    const groups = [4000, 1500, 900, 300, 80, 12, 3].map((n, g) => ({ ids: Array.from({ length: n }, (_, i) => g * 5000 + i), w: 90 }));
    const out = new Float32Array(40000 * 4), l = bubbles(groups, () => 3, b, out, { gap: 8, label: 34 });
    l.forEach((p, i) => { assert.ok(p.x - p.r >= b.x0 - 1 && p.x + p.r <= b.x1 + 1 && p.y - p.r - 34 >= b.y0 - 1 && p.y + p.r <= b.y1 + 1, `circle ${i} leaves the box`);
      l.forEach((q, j) => { if (j > i) assert.ok(Math.hypot(p.x - q.x, p.y - q.y) >= p.r + q.r - 1, `${i} and ${j} overlap`) }) });
    assert.ok(Math.max(...l.map(p => p.r)) > 60);
  }
});
test('an empty group gets a place but no dots', () => {
  const l = bubbles([{ ids: [0, 1], w: 50 }, { ids: [], w: 50 }], () => 3, box, new Float32Array(8), { gap: 8, label: 34 });
  assert.equal(l.length, 2); assert.ok(Number.isFinite(l[1].x) && l[1].r === 0);
});
test('columns stand on the floor and the tallest reaches the top', () => {
  const g = [Array.from({ length: 900 }, (_, i) => i), Array.from({ length: 90 }, (_, i) => 900 + i)], out = new Float32Array(990 * 4);
  const c = columns(g, () => 4, box, out, { max: 20 });
  assert.ok(Math.abs(c[0].top - box.y0) < 25, `top at ${c[0].top}`); assert.ok(c[1].top > c[0].top);
  for (let i = 0; i < 990; i++) { const [x, y] = read(out, i), k = i < 900 ? 0 : 1; assert.ok(y <= box.y1 && y >= box.y0 - 1); assert.ok(x >= c[k].x0 - 3 && x <= c[k].x1 + 3) }
});
test('a stack uses one dot per unit, coloured by part', () => {
  const cols = [{ parts: [{ v: 100, hue: 0 }, { v: 50, hue: 1 }] }, { parts: [{ v: 0, hue: 0 }, { v: 300, hue: 1 }] }], dots = Array.from({ length: 5000 }, (_, i) => i);
  const out = new Float32Array(5000 * 4), hue = new Float32Array(10000), s = stack(cols, dots, box, out, hue, [1, 5, 10]);
  const shown = dots.filter(i => out[i * 4 + 3] > 0);
  assert.equal(shown.length, Math.round(100 / s.unit) + Math.round(50 / s.unit) + Math.round(300 / s.unit));
  assert.equal(shown.filter(i => hue[i * 2] == 0).length, Math.round(100 / s.unit));
  for (const i of shown) assert.ok(out[i * 4 + 1] >= box.y0 - 1 && out[i * 4 + 1] <= box.y1);
});
test('units are round numbers', () => { assert.equal(niceUnit(170000), 200000); assert.equal(niceUnit(.3), 1); assert.equal(niceUnit(26), 50) });
test('a scene rests around its step, and the flight fills the way between', () => {
  assert.equal(hold(0), 0); assert.equal(hold(.2), 0); assert.equal(hold(.82), 1); assert.equal(hold(1), 1);
  assert.ok(Math.abs(hold(.51) - .5) < 1e-9);
  for (let f = 0; f < 1; f += .01) assert.ok(hold(f + .01) >= hold(f));
});
test('dots follow a line at even distances', () => {
  const l = along([[[0, 0], [30, 0], [30, 40]]], 10);
  assert.equal(l.length, 8); assert.deepEqual(l[0], [0, 0]);
  for (let i = 1; i < l.length; i++) assert.ok(Math.hypot(l[i][0] - l[i - 1][0], l[i][1] - l[i - 1][1]) <= 10.001);
});
test('drawings stay in their frame', () => {
  for (const kind of ['paper', 'hex', 'window']) { const l = along(icon(kind, 100, 80, 120, 3), 3);
    assert.ok(l.length > 60, kind); for (const [x, y] of l) assert.ok(Math.abs(x - 100) <= 61 && Math.abs(y - 80) <= 61, `${kind} ${x} ${y}`) }
});
test('a sun holds its core in the middle and uses one dot per unit', () => {
  const dots = Array.from({ length: 9000 }, (_, i) => i), out = new Float32Array(36000), s = sun([100, 9900], dots, box, out);
  assert.equal(s.core.length, Math.round(100 / s.unit)); assert.equal(s.core.length + s.rest.length, Math.round(100 / s.unit) + Math.round(9900 / s.unit));
  const far = i => Math.hypot(out[i * 4] - 500, out[i * 4 + 1] - 325);
  assert.ok(Math.max(...s.core.map(far)) < Math.min(...s.rest.map(far)) + 6);
  for (const i of [...s.core, ...s.rest]) assert.ok(far(i) <= 276);
});
