// Run from the repository root: node --test tests/test_place.mjs
import test from 'node:test';
import assert from 'node:assert/strict';
import { createRequire } from 'node:module';
const { clearCircle } = createRequire(import.meta.url)('../dashboard/place.js');

const gap = ({ x, y }, [a, b, c, d]) => Math.hypot(Math.max(a - x, 0, x - c), Math.max(b - y, 0, y - d));

test('a circle that is already clear stays where it was wanted', () => {
  const want = { x: 700, y: 400, r: 250 };
  assert.deepEqual(clearCircle(1040, 760, [[24, 22, 374, 220]], want), want);
});

test('the circle never touches the text or leaves the stage, at any size', () => {
  for (let W = 340; W <= 1500; W += 60) for (let H = 480; H <= 1000; H += 65) {
    const lead = W > 620 ? Math.min(350, W * .38) : W - 32;
    const boxes = [[16, 20, 16 + lead, 210], [16, H - 70, 16 + Math.min(360, W * .45), H - 16]];
    const c = clearCircle(W, H, boxes, { x: W * .6, y: H * .52, r: Math.min(W, H) * .45 });
    for (const b of boxes) assert.ok(gap(c, b) >= c.r, `${W}x${H} covers text`);
    assert.ok(c.x - c.r >= 0 && c.x + c.r <= W && c.y - c.r >= 0 && c.y + c.r <= H, `${W}x${H} leaves the stage`);
    assert.ok(c.r > 60, `${W}x${H} is only ${c.r}`);
  }
});

test('with no room at all it still returns a usable circle', () => {
  assert.ok(clearCircle(300, 300, [[0, 0, 300, 300]], { x: 150, y: 150, r: 100 }).r >= 40);
});
