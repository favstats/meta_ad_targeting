// Works out which report files cover a period, and adds them up.
(root => {
  const DAY = 864e5, ms = d => Date.parse(d + 'T00:00Z');
  const addDays = (d, n) => new Date(ms(d) + n * DAY).toISOString().slice(0, 10);
  const between = (a, b) => Math.round((ms(b) - ms(a)) / DAY);

  // Meta hides amounts of 100 or less in every report, so each extra report loses a
  // little. This picks the fewest reports that fit end to end, and steers around days
  // without a report (cost 40 a day) and reports that lack many countries.
  function cover(reports, from, to) {
    const n = between(from, to) + 1, ending = new Map(), best = [{ cost: 0 }];
    for (const r of reports) { const e = between(from, r.end) + 1; if (e >= 1 && e <= n) (ending.get(e) ?? ending.set(e, []).get(e)).push(r) }
    for (let i = 1; i <= n; i++) {
      best[i] = { cost: best[i - 1].cost + 40, prev: i - 1 };
      for (const r of ending.get(i) ?? []) {
        if (r.days > i) continue;
        const lost = r.missing ? r.missing.split(' ').length / 200 : 0, cost = best[i - r.days].cost + 1 + lost * +r.days * 3;
        if (cost < best[i].cost) best[i] = { cost, prev: i - r.days, r };
      }
    }
    const tiles = [], gaps = [];
    for (let i = n; i > 0; i = best[i].prev) best[i].r ? tiles.push(best[i].r) : gaps.unshift(addDays(from, i - 1));
    return { tiles, gaps };
  }

  // Adds up report files. kind: 0 exact amount, 1 always "100 or less", 2 no exchange rate.
  // bare: ran ads without a disclaimer 0 never, 1 sometimes, 2 always, 9 unknown.
  // Rows come back sorted by spend.
  function combine(files, pages, countries) {
    const slot = new Int32Array(pages).fill(-1), id = [], c = [], u = [], a = [], kind = [], bare = [];
    for (const f of files) countries.forEach((cc, k) => {
      const d = f[cc]; if (!d) return;
      for (let j = 0, p = 0; j < d.i.length; j++) {
        p += d.i[j]; let s = slot[p];
        if (s < 0) { s = slot[p] = id.length; id.push(p); c.push(k); u.push(0); a.push(0); kind.push(1); bare.push(9) }
        if (d.u[j] > 0) { u[s] += d.u[j]; kind[s] = 0 } else if (d.u[j] < 0 && kind[s] == 1) kind[s] = 2;
        if (d.a[j] > a[s]) a[s] = d.a[j];
        if (d.d && d.d[j] != '9') { const v = +d.d[j]; bare[s] = bare[s] == 9 || bare[s] == v ? v : 1 }
      }
    });
    const o = Uint32Array.from(id, (_, i) => i).sort((x, y) => u[y] - u[x] || x - y), pick = v => Array.from(o, i => v[i]);
    return { id: pick(id), c: pick(c), u: pick(u), a: pick(a), kind: pick(kind), bare: pick(bare) };
  }

  // Targeting files look back 30 days, so take one for every 30 days of the period.
  function snapshots(all, from, to) {
    const out = [];
    for (let end = to; end >= from; end = addDays(end, -30)) {
      const s = all.filter(x => Math.abs(between(x.asset, end)) <= 15).sort((x, y) => Math.abs(between(x.asset, end)) - Math.abs(between(y.asset, end)))[0];
      if (s && !out.includes(s.asset)) out.push(s.asset);
    }
    return out;
  }

  const api = { addDays, between, cover, combine, snapshots };
  if (typeof module == 'object' && module.exports) module.exports = api; else root.Period = api;
})(globalThis);
