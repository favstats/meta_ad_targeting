// Numbers and dates as the page writes them.
(root => {
  const day = (d, o) => new Date(d + 'T12:00').toLocaleDateString('en-GB', o);
  const usd = v => v >= 1e9 ? '$' + (v / 1e9).toFixed(1) + 'B' : v >= 9.95e7 ? '$' + Math.round(v / 1e6) + 'M' : v >= 999500 ? '$' + (v / 1e6).toFixed(1) + 'M' : v >= 1e4 ? '$' + Math.round(v / 1e3) + 'k' : '$' + Math.round(v).toLocaleString('en');
  const num = v => Math.round(v).toLocaleString('en');
  const pc = v => v > 0 && v < .01 ? '<1%' : v < 1 && v > .99 ? '>99%' : Math.round(v * 100) + '%';
  // Shares inside a sentence, where "<1%" would read badly.
  const pcw = v => v > 0 && v < .01 ? 'less than 1%' : v < 1 && v > .99 ? 'over 99%' : Math.round(v * 100) + '%';
  const W = ['zero', 'one', 'two', 'three', 'four', 'five', 'six', 'seven', 'eight', 'nine', 'ten'], cap = s => s[0].toUpperCase() + s.slice(1);
  const nth = n => n + (n % 100 > 10 && n % 100 < 14 ? 'th' : ['th', 'st', 'nd', 'rd'][n % 10] || 'th');
  const list = l => l.length < 2 ? l.join('') : l.slice(0, -1).join(', ') + ' and ' + l[l.length - 1];
  const n = (k, one, many = one + 's') => `${k <= 10 ? W[k] ?? num(k) : num(k)} ${k == 1 ? one : many}`;
  const times = r => r >= 10 ? `${Math.round(r)} times` : r >= 2.05 ? `${+r.toFixed(1)} times` : r >= 1.95 ? 'twice' : null;
  const api = { usd, num, pc, pcw, cap, nth, list, n, times,
    dm: d => day(d, { day: 'numeric', month: 'short' }), dmy2: d => day(d, { day: 'numeric', month: 'short', year: 'numeric' }),
    dmy: d => day(d, { day: 'numeric', month: 'long', year: 'numeric' }), my: d => day(d.slice(0, 7) + '-15', { month: 'long', year: 'numeric' }) };
  if (typeof module == 'object' && module.exports) module.exports = api; else root.Fmt = api;
})(globalThis);
