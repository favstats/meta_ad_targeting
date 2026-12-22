// Run from the repository root: node --test tests/test_period.mjs
import test from 'node:test';
import assert from 'node:assert/strict';
import { createRequire } from 'node:module';
const { cover, combine, addDays, snapshots } = createRequire(import.meta.url)('../dashboard/period.js');

// Reports for every day from `first` to `last`, except the ones in `skip` ("30 2026-05-01").
const reports = (first, last, skip = []) => {
  const out = [];
  for (const days of [1, 7, 30]) for (let d = first; d <= last; d = addDays(d, 1)) if (!skip.includes(`${days} ${d}`)) out.push({ days, end: d, missing: '' });
  return out;
};
const all = reports('2026-01-01', '2026-12-19');
const text = c => c.tiles.map(t => `${t.days}:${t.end}`).join(' ');

test('a period that matches a report uses just that report', () => {
  assert.equal(text(cover(all, '2026-11-20', '2026-12-19')), '30:2026-12-19');
  assert.equal(text(cover(all, '2026-12-19', '2026-12-19')), '1:2026-12-19');
});

test('any period is covered day for day, without overlap', () => {
  for (const [from, to] of [['2026-10-01', '2026-11-03'], ['2026-03-01', '2026-03-31'], ['2026-02-10', '2026-12-13'], ['2026-06-01', '2026-06-04']]) {
    const c = cover(all, from, to), seen = [];
    for (const t of c.tiles) for (let i = 0; i < t.days; i++) seen.push(addDays(t.end, -i));
    const want = []; for (let d = from; d <= to; d = addDays(d, 1)) want.push(d);
    assert.deepEqual(seen.sort(), want); assert.deepEqual(c.gaps, []);
  }
});

test('45 days take the fewest reports', () => assert.equal(cover(all, '2026-11-05', '2026-12-19').tiles.length, 4)); // 30 + 7 + 7 + 1

test('a missing report is replaced by others', () => {
  const c = cover(reports('2026-01-01', '2026-12-19', ['30 2026-12-19']), '2026-11-20', '2026-12-19');
  assert.deepEqual(c.gaps, []); assert.equal(c.tiles.reduce((s, t) => s + t.days, 0), 30);
});

test('a report that lacks many countries is avoided', () => {
  const r = all.map(x => x.days == 30 && x.end == '2026-12-19' ? { ...x, missing: Array(140).fill('XX').join(' ') } : x);
  assert.ok(!text(cover(r, '2026-11-20', '2026-12-19')).includes('30:'));
});

test('days nobody reported are listed as gaps', () => {
  const r = all.filter(x => x.end != '2026-12-14' || x.days != 1).filter(x => x.days == 1);
  assert.deepEqual(cover(r, '2026-12-13', '2026-12-15').gaps, ['2026-12-14']);
  assert.deepEqual(cover([], '2026-12-13', '2026-12-14').gaps, ['2026-12-13', '2026-12-14']);
});

test('date sums survive the end of the month, leap days and clock changes', () => {
  assert.equal(addDays('2024-02-28', 1), '2024-02-29'); assert.equal(addDays('2026-03-29', 1), '2026-03-30');
  assert.equal(addDays('2026-01-01', -1), '2025-12-31');
});

test('spend adds up over reports; "100 or less" only stays when there is never an amount', () => {
  const a = { US: { i: [3, 2, 4], u: [500, 0, 0], a: [4, 1, 1] }, VE: { i: [20], u: [-1], a: [2] } };
  const b = { US: { i: [5, 7], u: [150, 90], a: [3, 1] } };
  const c = combine([a, b], 30, ['US', 'VE']), row = id => { const k = c.id.indexOf(id); return [c.u[k], c.kind[k], c.a[k], c.c[k]] };
  assert.equal(c.id.length, 5);
  assert.deepEqual(row(3), [500, 0, 4, 0]);   // only in the first report
  assert.deepEqual(row(5), [150, 0, 3, 0]);   // small in one, exact in the other
  assert.deepEqual(row(9), [0, 1, 1, 0]);     // always "100 or less"
  assert.deepEqual(row(12), [90, 0, 1, 0]);
  assert.deepEqual(row(20), [0, 2, 2, 1]);    // no exchange rate
  assert.deepEqual([...c.u], [...c.u].sort((x, y) => y - x));
});

test('targeting snapshots follow the period, newest first', () => {
  const s = ['2026-08-06', '2026-10-01', '2026-10-08', '2026-11-05', '2026-12-17', '2026-12-20'].map(asset => ({ asset }));
  assert.deepEqual(snapshots(s, '2026-11-20', '2026-12-19'), ['2026-12-20']);
  assert.deepEqual(snapshots(s, '2026-12-19', '2026-12-19'), ['2026-12-20']);
  assert.deepEqual(snapshots(s, '2026-10-01', '2026-12-19'), ['2026-12-20', '2026-11-05', '2026-10-08']);
  assert.deepEqual(snapshots(s, '2025-01-01', '2025-01-30'), []);
});

test('missing disclaimers add up over reports', () => {
  const f = d => ({ US: { i: [0, 1, 1], u: [5, 5, 5], a: [1, 1, 1], ...(d && { d }) } });
  const c = combine([f('020'), f(null), f('022')], 3, ['US']);
  assert.deepEqual([0, 1, 2].map(id => c.bare[c.id.indexOf(id)]), [0, 2, 1]);   // never, always, sometimes
  assert.deepEqual(combine([f(null)], 3, ['US']).bare, [9, 9, 9]);
});
