/* Villouta Lab chill and growing degree day tracker: the page's script.
   It reads the files the tracker publishes next to this page (data/...) and draws
   everything from them. Nothing is computed here except what the reader asks to
   see: which station, which model, which view. */
(function () {
'use strict';

// ---------- settings ----------
var CFG = {
  data: 'data/',
  hidden: ['quonset'],   // decided 2026-12-23: Quonset never had a usable season
  hideSilent: true,      // a station with no recent data stays off the map until it reports again
  dailyChill: ['cp'],    // at daily stations only chill portions are close enough to show (validation report, check 6)
  oldAfterDays: 2,       // the page says so when the last update is older than this
  farMiles: 25,
  first: 'kingston'
};

// what the data files do not say about a station: its label on the map and a plain description
var EXTRA = {
  kingston: { label: 'Kingston (URI)', side: 'left', net: 'NOAA reference station (USCRN)' },
  providence: { label: 'Providence', side: 'right', net: 'Airport station, T.F. Green (ASOS)' },
  smithfield: { label: 'Smithfield', side: 'right', net: 'Airport station, North Central (ASOS)' },
  nfoster: { label: 'N. Foster', side: 'right', phone: 'left', net: 'Daily station, cooperative observer (COOP)' },
  quonset: { label: 'N. Kingstown', side: 'right', net: 'Airport station, Quonset (ASOS)' },
  newport: { label: 'Newport', side: 'right', net: 'Airport station, Newport State (ASOS)' },
  westerly: { label: 'Westerly', side: 'below', net: 'Airport station, Westerly State (ASOS)' },
  narragansett: { label: 'Westerly (USDA)', side: 'right', net: 'USDA soil-climate station (SCAN)' },
  blockisland: { label: 'Block Island', side: 'right', net: 'Airport station, Block Island State (ASOS)' },
  windham: { label: 'Windham', side: 'right', net: 'Airport station, Windham (ASOS)' },
  wthompson: { label: 'W. Thompson', side: 'left', net: 'Daily station, Army Corps dam (COOP)' },
  groton: { label: 'Groton', side: 'left', net: 'Airport station, Groton-New London (ASOS)' },
  worcester: { label: 'Worcester', side: 'right', net: 'Airport station, Worcester Regional (ASOS)' },
  taunton: { label: 'Taunton', side: 'right', net: 'Airport station, Taunton Municipal (ASOS)' },
  newbedford: { label: 'New Bedford', side: 'right', phone: 'up', net: 'Airport station, New Bedford Regional (ASOS)' }
};
// Where a name can stand beside its dot: the share of its own width and height that it is moved by, then
// pixels. The first four are the usual sides, then the corners, then in-between places for a crowded map.
var SIDE = { right: [0, -0.5, 14, 0], left: [-1, -0.5, -14, 0], below: [-0.5, 0, 0, 12], up: [-0.5, -1, 0, -11],
  ne: [0, -1, 9, -4], se: [0, 0, 9, 4], nw: [-1, -1, -9, -4], sw: [-1, 0, -9, 4],
  e1: [0, -0.8, 12, 0], e2: [0, -0.2, 12, 0], w1: [-1, -0.8, -12, 0], w2: [-1, -0.2, -12, 0],
  s1: [-0.25, 0, 0, 12], s2: [-0.75, 0, 0, 12], n1: [-0.25, -1, 0, -11], n2: [-0.75, -1, 0, -11] };
var SMALL = window.matchMedia ? window.matchMedia('(max-width:600px)') : { matches: false };   // a phone-width map has less room for labels
var STATES = { RI: 'Rhode Island', CT: 'Connecticut', MA: 'Massachusetts' };

// the models: `key` is the column in the data files
function gdd(key, opt, axis, csv) { return { key: key, opt: opt, axis: axis, unit: 'degree days', long: 'growing degree days', dec: 0, csv: csv }; }
var CHILL = {
  cp: { key: 'cp', opt: 'Chill portions (Dynamic model)', axis: 'Chill portions', unit: 'chill portions', long: 'chill portions', dec: 1, csv: 'chill_portions' },
  ch: { key: 'ch', opt: 'Chill hours, 32 to 45 \u00B0F', axis: 'Chill hours, 32 to 45\u00A0\u00B0F', unit: 'chill hours', long: 'chill hours', dec: 0, csv: 'chill_hours_32_to_45F' },
  ch45: { key: 'ch45', opt: 'Chill hours, below 45 \u00B0F', axis: 'Chill hours, below 45\u00A0\u00B0F', unit: 'chill hours', long: 'chill hours', dec: 0, csv: 'chill_hours_below_45F' },
  utah: { key: 'utah_neg', opt: 'Utah model', axis: 'Utah chill units', unit: 'chill units', long: 'Utah chill units', dec: 0, csv: 'utah_units_from_seasons_low_point', low: true },
  putah: { key: 'putah', opt: 'Positive Utah model', axis: 'Positive Utah chill units', unit: 'chill units', long: 'Positive Utah chill units', dec: 0, csv: 'positive_utah_units' },
  nc: { key: 'nc_neg', opt: 'North Carolina model', axis: 'North Carolina chill units', unit: 'chill units', long: 'North Carolina chill units', dec: 0, csv: 'north_carolina_units_from_seasons_low_point', low: true }
};
var CHILL_GROUPS = [['Main view', ['cp', 'ch']], ['More models', ['ch45', 'utah', 'putah', 'nc']]];
var HEAT = {
  gdd50: gdd('gdd50', 'Growing degree days, base 50 \u00B0F', 'Degree days, base 50\u00A0\u00B0F', 'gdd_base50_sine'),
  gdd32: gdd('gdd32', 'Growing degree days, base 32 \u00B0F', 'Degree days, base 32\u00A0\u00B0F', 'gdd_base32_sine'),
  gdd40: gdd('gdd40', 'Growing degree days, base 40 \u00B0F', 'Degree days, base 40\u00A0\u00B0F', 'gdd_base40_sine'),
  gdd43: gdd('gdd43', 'Growing degree days, base 43 \u00B0F', 'Degree days, base 43\u00A0\u00B0F', 'gdd_base43_sine'),
  gdd45: gdd('gdd45', 'Growing degree days, base 45 \u00B0F', 'Degree days, base 45\u00A0\u00B0F', 'gdd_base45_sine'),
  corn: { key: 'corn', opt: 'Corn growing degree days, 86/50 \u00B0F', axis: 'Degree days, 86/50\u00A0\u00B0F', unit: 'degree days', long: 'corn growing degree days', dec: 0, csv: 'corn_gdd_86_50' },
  gdd50avg: gdd('gdd50avg', 'Base 50 \u00B0F, average method', 'Degree days, base 50\u00A0\u00B0F, average', 'gdd_base50_average'),
  gdh: { key: 'gdh', opt: 'Growing degree hours', axis: 'Growing degree hours', unit: 'degree hours', long: 'growing degree hours', dec: 0, csv: 'growing_degree_hours', hourly: true }
};
// the option groups name the method, because two common methods give different totals for the same days
var HEAT_GROUPS = [['Main view: sine method', ['gdd50']], ['Other base temperatures, sine method', ['gdd32', 'gdd40', 'gdd43', 'gdd45']], ['Other methods', ['gdd50avg', 'corn', 'gdh']]];

// ---------- small helpers ----------
function $(id) { return document.getElementById(id); }
function esc(s) { return String(s == null ? '' : s).replace(/[&<>"']/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]; }); }
function pad(n) { return (n < 10 ? '0' : '') + n; }
function r1(n) { return Math.round(n * 10) / 10; }
var MON = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sept', 'Oct', 'Nov', 'Dec'];
function dayOfKey(k) { return MON[+k.slice(0, 2) - 1] + ' ' + (+k.slice(3)); }          // "12-22" -> "Dec 22"
function fmtDay(iso, year) { return dayOfKey(iso.slice(5)) + (year ? ', ' + iso.slice(0, 4) : ''); }
function fmt(v, dec) {
  if (v == null || !isFinite(v)) return '\u2013';
  return Number(v).toLocaleString('en-US', { minimumFractionDigits: dec || 0, maximumFractionDigits: dec || 0 });
}
function plural(n, one, many) { return Math.abs(n) === 1 ? one : many; }
function ordinal(n) { var s = ['th', 'st', 'nd', 'rd'], v = n % 100; return n + (s[(v - 20) % 10] || s[v] || s[0]); }
function median(a) { var b = a.slice().sort(function (x, y) { return x - y; }), n = b.length; return n ? (n % 2 ? b[(n - 1) / 2] : (b[n / 2 - 1] + b[n / 2]) / 2) : null; }
function miles(a, b) {
  var R = 3958.8, t = Math.PI / 180, dla = (b[0] - a[0]) * t, dlo = (b[1] - a[1]) * t;
  var h = Math.sin(dla / 2) * Math.sin(dla / 2) + Math.cos(a[0] * t) * Math.cos(b[0] * t) * Math.sin(dlo / 2) * Math.sin(dlo / 2);
  return 2 * R * Math.asin(Math.sqrt(h));
}

// the season calendars: every month-day of a season in order, Feb 29 included (as in the data files)
function seasonKeys(fam) {
  var out = [], d = fam === 'chill' ? new Date(Date.UTC(2023, 8, 1)) : new Date(Date.UTC(2024, 0, 1));
  var end = fam === 'chill' ? Date.UTC(2024, 3, 30) : Date.UTC(2024, 9, 31);
  for (; d.getTime() <= end; d.setUTCDate(d.getUTCDate() + 1)) out.push(pad(d.getUTCMonth() + 1) + '-' + pad(d.getUTCDate()));
  return out;
}
var KEYS = { chill: seasonKeys('chill'), heat: seasonKeys('heat') }, KIDX = { chill: {}, heat: {} };
['chill', 'heat'].forEach(function (f) { KEYS[f].forEach(function (k, i) { KIDX[f][k] = i; }); });

// map projection of the base picture (tools: scripts/make_map.py)
var BOX = { lon0: -72.75, lon1: -70.45, lat0: 40.95, lat1: 42.55 };
function mapXY(lat, lon) { return [(lon - BOX.lon0) / (BOX.lon1 - BOX.lon0) * 100, (BOX.lat1 - lat) / (BOX.lat1 - BOX.lat0) * 100]; }

// ---------- data ----------
var cache = {};
function getJSON(path, base) {
  var url = (base == null ? CFG.data : base) + path;
  if (!cache[url]) {
    cache[url] = fetch(url, { cache: 'no-cache' }).then(function (r) {
      if (!r.ok) throw new Error(url + ' answered ' + r.status);
      return r.json();
    });
    cache[url].catch(function () { delete cache[url]; });
  }
  return cache[url];
}
function stationFile(id) { return getJSON('station/' + id + '.json'); }
// every past season of one model at one station, day by day; asked for only when a reader picks another year
function seasonsFile(id, key) { return getJSON('seasons/' + id + '/' + key + '.json'); }

var INDEX = null, LIST = [], BYID = {}, OLD = '';     // OLD: what the status line says when the files are no longer renewed
// chillShow and heatShow: the season drawn as the main line; '' means the current one.
// chillYear and heatYear: the season drawn against it; '' means the newest other one (last season, as a rule).
var state = { sel: CFG.first, tab: null, view: 'season', cmp: 'providence', chillModel: 'cp', heatModel: 'gdd50', chillShow: '', heatShow: '', chillYear: '', heatYear: '', all: false };
var seq = 0;   // guards against a slow file arriving after a newer choice

function saveState() {
  try { localStorage.setItem('gt-state', JSON.stringify(state)); } catch (e) { /* private mode: nothing to keep */ }
}
function loadState(saved) {
  // a reload of the same visit brings everything back; a later visit remembers the station and the models,
  // and opens on the tab that fits the time of year
  var s = saved && typeof saved === 'object' && saved.sel ? saved : null, keep = ['sel', 'tab', 'view', 'cmp', 'chillModel', 'heatModel', 'chillShow', 'heatShow', 'chillYear', 'heatYear'];
  if (!s) { keep = ['sel', 'cmp', 'chillModel', 'heatModel']; try { s = JSON.parse(localStorage.getItem('gt-state') || 'null'); } catch (e) { s = null; } }
  if (s && typeof s === 'object') keep.forEach(function (k) { if (typeof s[k] === 'string') state[k] = s[k]; });
}

function isDaily(id) { return BYID[id] && BYID[id].kind === 'daily'; }
function models(fam) { return fam === 'chill' ? CHILL : HEAT; }
// the models a station can show: all of them at an hourly station, the trusted few at a daily one
function allowed(fam, ids) {
  var all = Object.keys(models(fam));
  if (fam === 'chill' && ids.some(isDaily)) return all.filter(function (m) { return CFG.dailyChill.indexOf(m) >= 0; });
  return all;
}
function shownIds() { return state.view === 'compare' ? [state.sel, cmpId()] : [state.sel]; }
function cmpId() {
  if (state.cmp !== state.sel && BYID[state.cmp]) return state.cmp;
  var alt = state.sel === 'kingston' ? 'providence' : 'kingston';
  if (BYID[alt] && alt !== state.sel) return alt;
  var other = LIST.filter(function (s) { return s.id !== state.sel; })[0];
  return other ? other.id : state.sel;
}
function modelId(fam) {
  var ok = allowed(fam, shownIds()), want = fam === 'chill' ? state.chillModel : state.heatModel;
  return ok.indexOf(want) >= 0 ? want : ok[0];
}
function plainName(s) { return s.map_name.replace(/, (CT|MA)$/, ''); }

// ---------- series on the season calendar ----------
function ptsThis(block, key, fam) {
  var v = block.this && block.this[key], out = [];
  if (!v) return out;
  block.dates.forEach(function (d, j) { var i = KIDX[fam][d.slice(5)]; if (i != null && v[j] != null) out.push([i, v[j]]); });
  return out;
}
function ptsLast(block, key, fam) {
  var v = block.last && block.last[key], out = [];
  if (!v) return out;
  if (v.length === KEYS[fam].length) v.forEach(function (x, i) { if (x != null) out.push([i, x]); });
  else block.dates.forEach(function (d, j) { var i = KIDX[fam][d.slice(5)]; if (i != null && v[j] != null) out.push([i, v[j]]); });   // older files stop at today's date
  return out;
}
function ptsOf(values, fam) {
  var out = [];
  if (values && values.length === KEYS[fam].length) values.forEach(function (x, i) { if (x != null) out.push([i, x]); });
  return out;
}
function normalOf(block, key) { return block.normal && block.normal[key] ? block.normal[key] : null; }
function lastIndex(block, fam) { return KIDX[fam][block.last_day.slice(5)]; }
function latest(block, key) { var v = block.this && block.this[key]; return v && v.length ? v[v.length - 1] : null; }
function lateStart(block, fam) { return KIDX[fam][block.first_day.slice(5)] > 15; }
function seasonWord(fam, cap) { var w = fam === 'chill' ? 'winter' : 'season'; return cap ? w.charAt(0).toUpperCase() + w.slice(1) : w; }
function seasonName(block, fam) { return fam === 'chill' ? 'Winter ' + block.season : 'The ' + block.season + ' season'; }
function usablePast(block, key) {
  return (block.past || []).filter(function (p) { return p.usable && p.total && p.total[key] != null; }).slice(-20);
}
// the seasons a reader can draw against the current one, newest first: the last season, then every complete one
function yearChoices(block, key) {
  var lastName = block.last && block.last[key] ? block.last.season : null, out = [];
  (block.past || []).forEach(function (p) {
    if (p.season === lastName || (p.usable && p.total && p.total[key] != null)) out.push(p);
  });
  return out.reverse();
}
// is the season in `last` the one right before the season on show? (a station may have had no whole season then)
function lastIsPrevious(block) { return !!block.last && +String(block.last.season).slice(0, 4) === +String(block.season).slice(0, 4) - 1; }
function pastOf(block, season) { return (block.past || []).filter(function (p) { return p.season === season; })[0] || null; }
// the season on show, in running text: "this winter" while it runs, by its years once it is over
function shownName(block, fam) { return block.in_progress ? 'this ' + seasonWord(fam) : fam === 'chill' ? 'winter ' + block.season : 'the ' + block.season + ' season'; }
// isLast: say "last winter", which is only clear while the winter on show is running
function yearName(fam, season, isLast, cap) {
  if (fam === 'chill') return isLast ? (cap ? 'Last winter' : 'last winter') : (cap ? 'Winter ' : 'winter ') + season;
  return season + ' season';
}

// ---------- charts ----------
var W = 520, PT = 30, PB = 180, X1 = 510;
function niceTicks(max) {
  if (!(max > 0)) max = 1;
  var best = null;
  [3, 4, 5].forEach(function (n) {
    var p = Math.pow(10, Math.floor(Math.log10(max / n))), steps = [1, 2, 2.5, 5, 10];
    for (var k = 0; k < steps.length; k++) {
      var top = steps[k] * p * n;
      if (top >= max * 0.999) { if (!best || top < best.top * 0.999) best = { top: top, step: steps[k] * p, n: n }; break; }
    }
  });
  var t = []; for (var j = 0; j <= best.n; j++) t.push(best.step * j);
  return t;
}
function tickText(v, step) { return fmt(v, step % 1 ? 1 : 0); }
function frame(maxValue, axisTitle) {
  var ticks = niceTicks(maxValue), top = ticks[ticks.length - 1], step = ticks[1] - ticks[0];
  var chars = Math.max.apply(null, ticks.map(function (t) { return tickText(t, step).length; }));
  var x0 = Math.max(44, Math.round(24 + chars * 6.7 + 7));
  var y = function (v) { return PB - (v / top) * (PB - PT); };
  var s = '<g stroke="#D2DBD7" stroke-width="1">';
  ticks.forEach(function (t) { s += '<line x1="' + x0 + '" y1="' + r1(y(t)) + '" x2="' + X1 + '" y2="' + r1(y(t)) + '"></line>'; });
  s += '</g><g text-anchor="end">';
  ticks.forEach(function (t) { s += '<text x="' + (x0 - 6) + '" y="' + r1(y(t) + 3.8) + '">' + tickText(t, step) + '</text>'; });
  s += '</g><text x="12" y="105" transform="rotate(-90 12 105)" text-anchor="middle">' + esc(axisTitle) + '</text>';
  return { x0: x0, y: y, svg: s, top: top };
}
function monthAxis(fam, x) {
  var keys = KEYS[fam], s = '<g text-anchor="middle">', marks = '<g stroke="#8FA39F" stroke-width="1">', start = 0;
  for (var i = 1; i <= keys.length; i++) {
    if (i === keys.length || keys[i].slice(0, 2) !== keys[start].slice(0, 2)) {
      s += '<text x="' + r1(x((start + i - 1) / 2)) + '" y="202">' + MON[+keys[start].slice(0, 2) - 1].slice(0, 3) + '</text>';
      if (start > 0) marks += '<line x1="' + r1(x(start)) + '" y1="' + PB + '" x2="' + r1(x(start)) + '" y2="' + (PB + 4) + '"></line>';
      start = i;
    }
  }
  return marks + '</g>' + s + '</g>';
}
function linePath(pts, x, y) { return pts.map(function (p, j) { return (j ? 'L' : 'M') + r1(x(p[0])) + ' ' + r1(y(p[1])); }).join(''); }
function open(label) { return '<svg class="chart" viewBox="0 0 ' + W + ' 214" role="img" aria-label="' + esc(label) + '">'; }

// where the pointer is on a day-by-day chart: the nearest day, its x position and what to say about it
function byDay(x0, n, read) {
  return function (px) {
    var i = Math.max(0, Math.min(n - 1, Math.round((px - x0) / (X1 - x0) * (n - 1))));
    return { hx: r1(x0 + i / (n - 1) * (X1 - x0)), text: read(i) };
  };
}

// one season against another, with the normal range: as a rule this season against the last one
//   other  { season: '2017-18', values: [...] } on the season calendar, or null for the last season
//   main   the same for the main line when the reader picked a past season, or null for the current season
function chartSeason(block, m, fam, other, main) {
  // a season that began late (a station that came back in mid-season) is drawn alone: nothing else is comparable
  var late = lateStart(block, fam), cur = main ? ptsOf(main.values, fam) : ptsThis(block, m.key, fam), nm = late ? null : normalOf(block, m.key), n = KEYS[fam].length;
  // pink is kept for the season in progress; a past season picked in its place is orange; the season compared with is dark teal
  var ink = main ? PAST_INK : NOW_INK, mainName = main ? yearName(fam, main.season, false) : '';
  var last = late ? [] : (other ? ptsOf(other.values, fam) : ptsLast(block, m.key, fam));
  var otherName = other ? yearName(fam, other.season, false) : block.in_progress && lastIsPrevious(block) ? 'last ' + seasonWord(fam) : block.last ? yearName(fam, block.last.season, false) : 'the one before';
  var max = 0;
  cur.concat(last).forEach(function (p) { if (p[1] > max) max = p[1]; });
  if (nm) nm.p90.forEach(function (v) { if (v != null && v > max) max = v; });
  var f = frame(max, m.axis), x = function (i) { return f.x0 + i / (n - 1) * (X1 - f.x0); }, y = f.y;
  var s = open((main ? yearName(fam, main.season, false, true) : seasonName(block, fam)) + ' at this station: ' + m.long + ' day by day, with ' + otherName + ' and the normal range') + f.svg;
  if (nm) {
    var lo = [], hi = [], mid = [];
    for (var i = 0; i < n; i++) if (nm.p10[i] != null && nm.p90[i] != null) { lo.push([i, nm.p10[i]]); hi.push([i, nm.p90[i]]); if (nm.p50[i] != null) mid.push([i, nm.p50[i]]); }
    if (lo.length > 1) {
      s += '<path d="' + linePath(hi, x, y) + linePath(lo.slice().reverse(), x, y).replace(/^M/, 'L') + 'Z" fill="#E8EDE9"></path>';
      s += '<path d="' + linePath(mid, x, y) + '" fill="none" stroke="#8FA39F" stroke-width="1.2"></path>';
    }
  }
  // the compared season: a full line like the main one, a little thinner, ending in a diamond where the main one ends in a dot
  if (last.length > 1) {
    var le = last[last.length - 1], lx = r1(x(le[0])), ly = r1(y(le[1]));
    s += '<path d="' + linePath(last, x, y) + '" fill="none" stroke="' + CMP_INK + '" stroke-width="2.5" stroke-linecap="round" stroke-linejoin="round"></path>';
    s += '<rect x="' + r1(lx - 4.5) + '" y="' + r1(ly - 4.5) + '" width="9" height="9" transform="rotate(45 ' + lx + ' ' + ly + ')" fill="' + CMP_INK + '"></rect>';
  }
  if (cur.length) {
    var end = cur[cur.length - 1], ex = r1(x(end[0])), ey = r1(y(end[1]));
    if (cur.length > 1) s += '<path d="' + linePath(cur, x, y) + '" fill="none" stroke="' + ink + '" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"></path>';
    if (block.in_progress && !main) {
      var right = ex > 440;
      s += '<line x1="' + ex + '" y1="26" x2="' + ex + '" y2="' + PB + '" stroke="' + NOW_INK + '" stroke-width="1" stroke-dasharray="2 3"></line>';
      s += '<text x="' + (right ? ex - 6 : ex + 6) + '" y="22"' + (right ? ' text-anchor="end"' : '') + ' style="fill:' + NOW_INK + '">' + fmtDay(block.last_day) + '</text>';
    }
    s += '<circle cx="' + ex + '" cy="' + ey + '" r="5" fill="' + ink + '"></circle>';
  }
  s += monthAxis(fam, x);
  s += '<line class="hair" x1="0" y1="26" x2="0" y2="' + PB + '" stroke="#13272D" stroke-width="1" visibility="hidden"></line>';
  s += '<rect class="hit" x="' + f.x0 + '" y="' + (PT - 6) + '" width="' + (X1 - f.x0) + '" height="' + (PB - PT + 10) + '" fill="transparent"></rect></svg>';
  var look = {};
  cur.forEach(function (p) { look[p[0]] = p[1]; });
  var lastAt = {}; last.forEach(function (p) { lastAt[p[0]] = p[1]; });
  return { svg: s, locate: byDay(f.x0, n, function (i) {
    var parts = [];
    if (look[i] != null) parts.push(main ? mainName + ' ' + fmt(look[i], m.dec) : block.in_progress ? fmt(look[i], m.dec) + ' this ' + seasonWord(fam) : yearName(fam, block.season, false) + ' ' + fmt(look[i], m.dec));
    if (nm && nm.p50[i] != null) parts.push('normal ' + fmt(nm.p50[i], m.dec) + ' (' + fmt(nm.p10[i], m.dec) + ' to ' + fmt(nm.p90[i], m.dec) + ')');
    if (lastAt[i] != null) parts.push(otherName + ' ' + fmt(lastAt[i], m.dec));
    return dayOfKey(KEYS[fam][i]) + ': ' + (parts.length ? parts.join(' \u00B7 ') : 'no value');
  }) };
}

// two stations in one season
function chartCompare(a, b, m, fam) {
  var pa = ptsThis(a, m.key, fam), pb = ptsThis(b, m.key, fam), n = KEYS[fam].length, max = 0;
  pa.concat(pb).forEach(function (p) { if (p[1] > max) max = p[1]; });
  var f = frame(max, m.axis), x = function (i) { return f.x0 + i / (n - 1) * (X1 - f.x0); }, y = f.y;
  var s = open(m.long + ' this ' + seasonWord(fam) + ' at the two stations, day by day') + f.svg;
  var ea = pa[pa.length - 1], eb = pb[pb.length - 1];
  if (a.in_progress && ea) {
    var ex = r1(x(ea[0])), right = ex > 440;
    s += '<line x1="' + ex + '" y1="26" x2="' + ex + '" y2="' + PB + '" stroke="#4B6066" stroke-width="1" stroke-dasharray="2 3"></line>';
    s += '<text x="' + (right ? ex - 6 : ex + 6) + '" y="22"' + (right ? ' text-anchor="end"' : '') + '>' + fmtDay(a.last_day) + '</text>';
  }
  if (pb.length > 1) s += '<path d="' + linePath(pb, x, y) + '" fill="none" stroke="#184453" stroke-width="2.5" stroke-dasharray="7 4"></path>';
  if (pa.length > 1) s += '<path d="' + linePath(pa, x, y) + '" fill="none" stroke="#BF2F6A" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"></path>';
  if (eb) { var bx = r1(x(eb[0])), by = r1(y(eb[1])); s += '<rect x="' + (bx - 5) + '" y="' + (by - 5) + '" width="10" height="10" transform="rotate(45 ' + bx + ' ' + by + ')" fill="#184453"></rect>'; }
  if (ea) s += '<circle cx="' + r1(x(ea[0])) + '" cy="' + r1(y(ea[1])) + '" r="5" fill="#BF2F6A"></circle>';
  s += monthAxis(fam, x);
  s += '<line class="hair" x1="0" y1="26" x2="0" y2="' + PB + '" stroke="#13272D" stroke-width="1" visibility="hidden"></line>';
  s += '<rect class="hit" x="' + f.x0 + '" y="' + (PT - 6) + '" width="' + (X1 - f.x0) + '" height="' + (PB - PT + 10) + '" fill="transparent"></rect></svg>';
  var la = {}, lb = {}; pa.forEach(function (p) { la[p[0]] = p[1]; }); pb.forEach(function (p) { lb[p[0]] = p[1]; });
  return { svg: s, locate: byDay(f.x0, n, function (i) {
    var parts = [];
    if (la[i] != null) parts.push(BYID[state.sel].map_name + ' ' + fmt(la[i], m.dec));
    if (lb[i] != null) parts.push(BYID[cmpId()].map_name + ' ' + fmt(lb[i], m.dec));
    return dayOfKey(KEYS[fam][i]) + ': ' + (parts.length ? parts.join(' \u00B7 ') : 'no value');
  }) };
}

// one bar for each earlier season
function chartYears(block, m, fam) {
  var past = usablePast(block, m.key), now = latest(block, m.key), live = block.in_progress;
  var totals = past.map(function (p) { return p.total[m.key]; }), typical = totals.length >= 3 ? median(totals) : null;
  var max = Math.max.apply(null, totals.concat([now || 0, 1]));
  var f = frame(max, m.axis), y = f.y, slots = past.length + 1, slot = (X1 - f.x0) / slots, bw = Math.min(14, slot * 0.64);
  var cx = function (j) { return f.x0 + slot * (j + 0.5); };
  var endYear = function (label) { return fam === 'chill' ? String(+label.slice(0, 4) + 1) : label; };
  var s = open('One bar for each earlier ' + seasonWord(fam) + ' at this station, next to this ' + seasonWord(fam) + ': ' + m.long) + f.svg, tips = [];
  past.forEach(function (p, j) {
    var tot = p.total[m.key], sofar = live && p.todate ? p.todate[m.key] : null, bx = r1(cx(j) - bw / 2);
    var tip = seasonWord(fam, true) + ' ' + p.season + ': ' + (sofar != null ? fmt(sofar, m.dec) + ' by ' + fmtDay(block.last_day) + ', ' : '') + fmt(tot, m.dec) + ' in all';
    tips.push(tip);
    s += '<g>';
    s += '<rect x="' + bx + '" y="' + r1(y(Math.max(tot, 0))) + '" width="' + r1(bw) + '" height="' + r1(Math.max(PB - y(Math.max(tot, 0)), 0)) + '" fill="#D5E4E4" stroke="#6E9AA0" stroke-width="1"></rect>';
    if (sofar != null && sofar > 0) s += '<rect x="' + bx + '" y="' + r1(y(sofar)) + '" width="' + r1(bw) + '" height="' + r1(PB - y(sofar)) + '" fill="#184453"></rect>';
    s += '</g>';
  });
  tips.push(now == null ? 'No value yet' : (live ? 'This ' + seasonWord(fam) + ' so far, through ' + fmtDay(block.last_day) + ': ' : seasonName(block, fam).replace(/^The /, '') + ': ') + fmt(now, m.dec));
  if (now != null) {
    s += '<g><rect x="' + r1(cx(past.length) - bw / 2) + '" y="' + r1(y(Math.max(now, 0))) + '" width="' + r1(bw) + '" height="' + r1(Math.max(PB - y(Math.max(now, 0)), 0.5)) + '" fill="#BF2F6A"></rect></g>';
  }
  if (typical != null) s += '<line x1="' + f.x0 + '" y1="' + r1(y(typical)) + '" x2="' + X1 + '" y2="' + r1(y(typical)) + '" stroke="#13272D" stroke-width="1.4" stroke-dasharray="6 4"></line>';
  s += '<g text-anchor="middle">';
  var every = past.length > 12 ? 5 : (past.length > 6 ? 2 : 1);
  past.forEach(function (p, j) { if (j % every === 0) s += '<text x="' + r1(cx(j)) + '" y="202">' + endYear(p.season) + '</text>'; });
  s += '<text x="' + r1(cx(past.length)) + '" y="202" style="fill:#BF2F6A">' + (live ? 'Now' : endYear(block.season)) + '</text></g>';
  s += '<rect class="mark" x="0" y="' + (PT - 6) + '" width="' + r1(slot) + '" height="' + (PB - PT + 10) + '" fill="#13272D" fill-opacity="0.07" visibility="hidden"></rect>';
  s += '<rect class="hit" x="' + f.x0 + '" y="' + (PT - 6) + '" width="' + (X1 - f.x0) + '" height="' + (PB - PT + 10) + '" fill="transparent"></rect></svg>';
  return { svg: s, past: past, typical: typical, now: now, locate: function (px) {
    var j = Math.max(0, Math.min(slots - 1, Math.floor((px - f.x0) / slot)));
    return { bx: r1(f.x0 + j * slot), text: tips[j] };
  } };
}

// ---------- the panel ----------
// two past seasons against each other: how far apart they ended
function headlineTwoYears(block, m, fam, a, b) {
  var pa = pastOf(block, a), pb = b ? pastOf(block, b) : null;
  var ta = pa && pa.total ? pa.total[m.key] : null, tb = pb && pb.total ? pb.total[m.key] : null;
  var A = fam === 'chill' ? 'Winter ' + a : 'The ' + a + ' season', B = fam === 'chill' ? 'winter ' + b : 'the ' + b + ' season';
  if (ta == null) return A;
  if (tb == null) return A + ' ended with ' + fmt(ta, m.dec) + ' ' + m.unit;
  // the difference is taken between the two totals as the legend prints them, so that a reader who subtracts them gets the same number
  var shown = function (v) { var n = parseFloat(fmt(v, m.dec).replace(/,/g, '')); return isNaN(n) ? v : n; };
  var diff = +(shown(ta) - shown(tb)).toFixed(m.dec);
  if (diff === 0) return A + ' and ' + B + ' ended level, at ' + fmt(ta, m.dec) + ' ' + m.unit;
  return A + ' ended with ' + fmt(Math.abs(diff), m.dec) + ' ' + (diff > 0 ? 'more' : 'fewer') + ' ' + m.unit + ' than ' + B;
}
function headlineSeason(block, m, fam) {
  var w = seasonWord(fam), nm = normalOf(block, m.key), vs = block.vs_normal_days ? block.vs_normal_days[m.key] : null, now = latest(block, m.key);
  if (!nm) return 'No normal yet for this station: it has fewer than 10 complete ' + w + 's on record';
  if (vs == null) {
    if (lateStart(block, fam)) return 'Readings began ' + fmtDay(block.first_day) + ', so this ' + w + ' is not compared with normal';
    var endNormal = nm.p50[lastIndex(block, fam)];
    if (now != null && endNormal > 0 && !block.in_progress) {
      var pct = Math.round(Math.abs(now / endNormal - 1) * 100);
      return seasonName(block, fam) + (pct === 0 ? ' ended right at a normal ' + w : ' ended ' + pct + '% ' + (now >= endNormal ? 'above' : 'below') + ' a normal ' + w);
    }
    if (now == null) return 'No value for this ' + w + ' yet';
    var whole = null;                                   // what a normal season adds up to: the last value of its curve
    for (var i = nm.p50.length - 1; i >= 0 && whole == null; i--) if (nm.p50[i] != null) whole = nm.p50[i];
    if (whole != null && now > whole) return 'Already past the total of a normal ' + w;
    // the engine gives no day count while neither this season nor a normal one has built up 2% of a normal total
    return 'Too early to compare with a normal ' + w + ': ' + (fam === 'chill' ? 'chill' : 'heat') + ' has barely started to build';
  }
  var d = Math.abs(vs), days = d + ' ' + plural(d, 'day', 'days');
  if (block.in_progress) return vs === 0 ? 'Right at a normal ' + w + ' for this date' : 'About ' + days + (vs > 0 ? ' ahead of' : ' behind') + ' a normal ' + w;
  return vs === 0 ? seasonName(block, fam) + ' ended right at normal' : seasonName(block, fam) + ' ran about ' + days + (vs > 0 ? ' ahead of' : ' behind') + ' normal';
}
function headlineYears(block, m, fam, c) {
  var n = c.past.length, w = seasonWord(fam), stuff = fam === 'chill' ? 'chill' : 'heat';
  if (!n) return 'No earlier complete ' + w + ' on record at this station';
  if (c.now == null) return 'No value for this ' + w + ' yet';
  if (block.in_progress) {
    if (c.now <= 0) return 'No ' + stuff + ' has built up yet this ' + w;
    var k = c.past.filter(function (p) { return p.todate && p.todate[m.key] != null && p.todate[m.key] < c.now; }).length;
    return 'More ' + stuff + ' by this date than in ' + k + ' of the last ' + n + ' ' + w + 's';
  }
  var rank = 1 + c.past.filter(function (p) { return p.total[m.key] > c.now; }).length;
  return seasonName(block, fam) + (fam === 'chill' ? ' had the ' + ordinal(rank) + ' most chill' : ' was the ' + ordinal(rank) + ' warmest') + ' of the last ' + (n + 1) + ' ' + w + 's';
}
function headlineCompare(a, b, m, fam, A, B) {
  var va = latest(a, m.key), vb = latest(b, m.key);
  if (va == null || vb == null) return 'One of the two stations has no value for this ' + seasonWord(fam);
  var same = a.last_day === b.last_day, d = va - vb, amount = fmt(Math.abs(d), m.dec) + ' ' + m.unit;
  var late = !same ? ' (latest days: ' + fmtDay(a.last_day) + ' and ' + fmtDay(b.last_day) + ')' : '';
  if (Math.abs(d) < Math.pow(10, -m.dec) / 2) return A + ' and ' + B + ' are even' + late;
  if (a.in_progress) return A + ' is ' + amount + (d > 0 ? ' ahead of ' : ' behind ') + B + late;
  return A + ' ended ' + (fam === 'chill' ? 'the winter ' : a.season + ' ') + amount + (d > 0 ? ' ahead of ' : ' behind ') + B;
}

// tag: a small label over the number saying whose number it is (this winter, or a normal winter)
function tile(big, label, small, tag, ref) {
  return '<div class="tile' + (ref ? ' ref' : '') + '">' + (tag ? '<em>' + tag + '</em>' : '') + '<b>' + big + '</b><span>' + label + '</span><small>' + small + '</small></div>';
}
// The big numbers always belong to the station's current season, whatever the chart below is drawing
// (the year menus can put two past seasons there), so each one says so.
function nowTag(block, fam) {
  if (block.in_progress) return fam === 'chill' ? 'This winter' : 'This season';
  return fam === 'chill' ? 'Winter ' + esc(block.season) : esc(block.season) + ' season';
}
function sinceText(block, fam) {
  if (block.in_progress) return 'since ' + fmtDay(block.first_day);
  return fmtDay(block.first_day) + ' to ' + fmtDay(block.last_day, true);
}
function tiles(st, block, fam) {
  var nmSeasons = block.normal ? block.normal.seasons : 0, w = seasonWord(fam), li = lastIndex(block, fam), out = '';
  var normalTile = function (m) {
    var nm = normalOf(block, m.key);
    if (!nm || nm.p50[li] == null || lateStart(block, fam)) return '';
    return tile(fmt(nm.p50[li], m.dec), 'For the same ' + (block.in_progress ? 'date' : 'dates'), 'middle of the last ' + nmSeasons + ' ' + w + 's', 'Normal ' + w, true);
  };
  var tag = nowTag(block, fam);
  if (fam === 'chill') {
    if (st.kind === 'daily') {
      out = tile(fmt(latest(block, 'cp'), 1), 'Chill portions, Dynamic model', 'estimate \u00B7 ' + sinceText(block, fam), tag) + normalTile(CHILL.cp);
    } else {
      out = tile(fmt(latest(block, 'ch'), 0), 'Chill hours, 32 to 45\u00A0\u00B0F', sinceText(block, fam), tag) + tile(fmt(latest(block, 'cp'), 1), 'Chill portions, Dynamic model', sinceText(block, fam), tag);
    }
  } else {
    out = tile(fmt(latest(block, 'gdd50'), 0), 'Growing degree days, base 50\u00A0\u00B0F, sine method', sinceText(block, fam), tag) + normalTile(HEAT.gdd50);
  }
  return out;
}

function fillModelSelect(fam) {
  var ok = allowed(fam, shownIds()), groups = fam === 'chill' ? CHILL_GROUPS : HEAT_GROUPS, M = models(fam), html = '';
  groups.forEach(function (g) {
    var opts = g[1].filter(function (id) { return ok.indexOf(id) >= 0; });
    if (opts.length) html += '<optgroup label="' + esc(g[0]) + '">' + opts.map(function (id) { return '<option value="' + id + '">' + esc(M[id].opt) + '</option>'; }).join('') + '</optgroup>';
  });
  var sel = $('model'); sel.innerHTML = html; sel.value = modelId(fam);
}

function attachReadout(svgBox, c) {
  var svg = svgBox.querySelector('svg'), hit = svg && svg.querySelector('.hit'), out = $('readout');
  if (!hit) return;
  var hair = svg.querySelector('.hair'), mark = svg.querySelector('.mark');
  var move = function (ev) {
    var box = svg.getBoundingClientRect(), at = c.locate((ev.clientX - box.left) / box.width * W);
    if (hair && at.hx != null) { hair.setAttribute('x1', at.hx); hair.setAttribute('x2', at.hx); hair.setAttribute('visibility', 'visible'); }
    if (mark && at.bx != null) { mark.setAttribute('x', at.bx); mark.setAttribute('visibility', 'visible'); }
    out.textContent = at.text;
  };
  hit.addEventListener('pointermove', move);
  hit.addEventListener('pointerdown', move);
  hit.addEventListener('pointerleave', function () {
    if (hair) hair.setAttribute('visibility', 'hidden');
    if (mark) mark.setAttribute('visibility', 'hidden');
    out.textContent = '';
  });
}

var NOW_INK = '#BF2F6A', PAST_INK = '#D55E00', CMP_INK = '#184453';
// a legend swatch for a line of the season chart: the line with its end mark (a dot, or a diamond for the compared season)
function swLine(ink, diamond) {
  return '<svg class="sw-svg" width="26" height="12" viewBox="0 0 26 12" aria-hidden="true"><line x1="0" y1="6" x2="26" y2="6" stroke="' + ink + '" stroke-width="' + (diamond ? 2.5 : 3) + '"></line>' +
    (diamond ? '<rect x="9.5" y="2.5" width="7" height="7" transform="rotate(45 13 6)" fill="' + ink + '"></rect>' : '<circle cx="13" cy="6" r="4" fill="' + ink + '"></circle>') + '</svg>';
}
var SW_PINK = '<svg width="26" height="12" viewBox="0 0 26 12" aria-hidden="true"><line x1="0" y1="6" x2="26" y2="6" stroke="#BF2F6A" stroke-width="3"></line><circle cx="13" cy="6" r="4.5" fill="#BF2F6A"></circle></svg>';
var SW_TEAL = '<svg width="26" height="12" viewBox="0 0 26 12" aria-hidden="true"><line x1="0" y1="6" x2="26" y2="6" stroke="#184453" stroke-width="2.5" stroke-dasharray="7 4"></line><rect x="9" y="2" width="8" height="8" transform="rotate(45 13 6)" fill="#184453"></rect></svg>';

function allModelsTable(st, block, fam) {
  var ok = allowed(fam, [st.id]), M = models(fam), w = seasonWord(fam), li = lastIndex(block, fam), live = block.in_progress;
  var lastSeason = block.last ? block.last.season : null;
  var rows = ok.map(function (id) {
    var m = M[id], nm = normalOf(block, m.key), vs = block.vs_normal_days ? block.vs_normal_days[m.key] : null, lp = ptsLast(block, m.key, fam), lastV = null;
    lp.forEach(function (p) { if (p[0] === li) lastV = p[1]; });
    var vsText = vs == null ? '\u2013' : (vs === 0 ? 'on normal' : Math.abs(vs) + ' ' + plural(vs, 'day', 'days') + (vs > 0 ? ' ahead' : ' behind'));
    return '<tr><th scope="row">' + esc(m.opt) + (m.low ? ' <span class="sr">, </span><small style="display:block;font-weight:400;color:#4B6066">from the season\u2019s lowest point</small>' : '') + '</th><td>' + fmt(latest(block, m.key), m.dec) + '</td><td>' +
      (nm && !lateStart(block, fam) ? fmt(nm.p50[li], m.dec) : '\u2013') + '</td><td>' + vsText + '</td><td>' + fmt(lastV, m.dec) + '</td></tr>';
  }).join('');
  var when = live ? 'through ' + fmtDay(block.last_day, true) : fmtDay(block.first_day) + ' to ' + fmtDay(block.last_day, true);
  return '<table><caption>' + esc(st.map_name) + ', ' + (fam === 'chill' ? 'winter chill' : 'heat') + ', ' + when + (st.kind === 'daily' ? '. Estimates from daily highs and lows.' : '') + '</caption><thead><tr><th scope="col">Model</th><th scope="col">' +
    (live ? 'This ' + w + ' so far' : seasonName(block, fam).replace(/^The /, '')) + '</th><th scope="col">Normal for ' + (live ? 'the date' : 'the same dates') + '</th><th scope="col">Against normal</th><th scope="col">' +
    (lastSeason ? (fam === 'chill' ? 'Winter ' : '') + esc(lastSeason) + (live ? ', same date' : '') : 'Last ' + w) + '</th></tr></thead><tbody>' + rows + '</tbody></table>';
}

function render() {
  var my = ++seq, st = BYID[state.sel], fam = state.tab;
  if (!st) return;
  saveState();
  renderMap();
  $('station').value = st.id;
  $('st-name').textContent = st.map_name;
  $('st-sub').textContent = (EXTRA[st.id] ? EXTRA[st.id].net : (st.kind === 'daily' ? 'Daily station' : 'Hourly station')) + ' \u00B7 data through ' + (st.data_through ? fmtDay(st.data_through, true) : 'no recent day');
  $('tab-chill').setAttribute('aria-pressed', String(fam === 'chill'));
  $('tab-heat').setAttribute('aria-pressed', String(fam === 'heat'));
  ['season', 'years', 'compare'].forEach(function (v) { $('view-' + v).setAttribute('aria-pressed', String(state.view === v)); });
  $('cmp-row').hidden = state.view !== 'compare';
  if (state.view !== 'season') $('yr-row').hidden = true;
  $('cmp-a').value = st.id; $('cmp-b').value = cmpId();
  fillModelSelect(fam);

  var need = [stationFile(st.id)], year = state.view === 'season' ? (state[fam + 'Year'] || state[fam + 'Show']) : '';
  if (state.view === 'compare') need.push(stationFile(cmpId())); else need.push(null);
  // another year's curve is a file of its own; if it cannot be had, the chart still comes, with last season
  if (year) need.push(seasonsFile(st.id, models(fam)[modelId(fam)].key).catch(function () { return null; }));
  Promise.all(need).then(function (files) {
    if (my !== seq) return;
    $('load-msg').hidden = true; $('panel').hidden = false;
    draw(st, files[0], files[1], fam, files[2]);
  }).catch(function () {
    if (my !== seq) return;
    $('panel').hidden = true;
    var msg = $('load-msg'); msg.hidden = false;
    msg.innerHTML = 'The numbers for this station could not be loaded. Check your connection, then <button type="button" class="btn" id="retry">Try again</button>';
    $('retry').addEventListener('click', render);
  });
}

function draw(st, file, file2, fam, curves) {
  var block = file[fam], M = models(fam), m = M[modelId(fam)], w = seasonWord(fam);
  var box = $('chart-box'), keys = $('keys'), note = $('view-note'), head = $('headline');
  $('readout').textContent = ''; note.hidden = true; note.textContent = '';
  $('dl-msg').hidden = true; $('dl-all-msg').hidden = true;      // a "saved" line belongs to the chart it was saved from
  var light = OLD && file.status.level === 'ok' ? { level: 'amber', text: OLD } : file.status;
  $('status').className = 'status ' + (light.level === 'ok' ? '' : light.level);
  $('status-text').textContent = light.text;
  var loc = 'https://www.google.com/maps/search/?api=1&query=' + file.lat + ',' + file.lon;
  var srcLine = function (f) { return esc(f.source.label) + ', ' + esc(f.station_name); };
  $('src').innerHTML = (state.view === 'compare' && file2 ? 'Sources: ' + srcLine(file) + '; ' + srcLine(file2) : 'Source: ' + srcLine(file)) +
    ' \u00B7 <a href="' + loc + '" rel="noopener">Where the station is</a> \u00B7 <a href="methods.html#cite">How to cite</a>';

  draw.current = null;
  if (!block || !block.dates || !block.dates.length) {
    $('all-dl').hidden = true; $('dl-all-msg').hidden = true;
    $('tiles').innerHTML = ''; box.innerHTML = ''; keys.innerHTML = '';
    head.textContent = 'No ' + (fam === 'chill' ? 'winter chill' : 'heat') + ' numbers for this station ' + (INDEX[fam + '_in_progress'] ? 'yet this ' + w : fam === 'chill' ? 'for winter ' + INDEX.chill_season : 'for the ' + INDEX.heat_season + ' season');
    $('daily-note').hidden = true; $('all-box').hidden = true; $('method-note').hidden = true; $('yr-row').hidden = true;
    return;
  }
  $('tiles').innerHTML = tiles(st, block, fam);

  // which method the big heat number uses, and what the other common method gives for the same dates
  var mnote = $('method-note'), byAverage = fam === 'heat' ? latest(block, 'gdd50avg') : null;
  mnote.hidden = fam !== 'heat';
  if (fam === 'heat') {
    mnote.innerHTML =
      (byAverage == null ? 'The average method gives lower totals. ' : 'The average method, (high + low) \u00F7 2 \u2212 50, gives <b>' + fmt(byAverage, 0) + '</b> for the same dates. ') +
      'Use the one your guide uses. <a href="#heat-models">How the two differ</a>';
  }

  // the note for stations that report one high and one low a day
  var dailies = shownIds().filter(isDaily).map(function (id) { return BYID[id].map_name; });
  var showNote = dailies.length > 0 && (fam === 'chill' || m === HEAT.gdh);
  $('daily-note').hidden = !showNote;
  if (showNote) {
    var what = fam === 'chill' ? 'chill portions' : 'degree hours';
    $('daily-note').textContent = dailies.length === 2
      ? dailies.join(' and ') + ' report one high and one low a day, so their ' + what + ' are estimates from those readings.'
      : dailies[0] + ' reports one high and one low a day, so its ' + what + ' are an estimate from those two readings.' + (fam === 'chill' ? ' The other chill models are not shown here: from daily readings they come out too far off.' : '');
  }

  var nowText = fmt(latest(block, m.key), m.dec) + ' ' + m.long, c;
  var shown = { view: state.view === 'compare' || state.view === 'years' ? state.view : 'season' };     // what the chart holds, for the download
  if (state.view === 'compare') { shown.st2 = BYID[cmpId()]; shown.file2 = file2 || null; }
  if (state.view === 'compare' && file2 && file2[fam] && file2[fam].dates && file2[fam].dates.length) {
    var other = file2[fam], A = st.map_name, B = BYID[cmpId()].map_name;
    c = chartCompare(block, other, m, fam);
    head.textContent = headlineCompare(block, other, m, fam, A, B);
    box.innerHTML = c.svg; attachReadout(box, c);
    keys.className = 'cmp-keys';
    keys.innerHTML = '<div><b>' + SW_PINK + esc(A) + '</b><span>' + nowText + '</span></div><div><b>' + SW_TEAL + esc(B) + '</b><span>' + fmt(latest(other, m.key), m.dec) + ' ' + m.long + '</span></div>';
  } else if (state.view === 'compare') {
    head.textContent = BYID[cmpId()].map_name + ' has no ' + (fam === 'chill' ? 'winter chill' : 'heat') + ' numbers this ' + w;
    box.innerHTML = ''; keys.innerHTML = '';
  } else if (state.view === 'years') {
    c = chartYears(block, m, fam);
    head.textContent = headlineYears(block, m, fam, c);
    box.innerHTML = c.svg; attachReadout(box, c);
    keys.className = 'keys';
    keys.innerHTML = (block.in_progress
      ? '<span><span class="sw-box" style="background:#184453"></span>By ' + fmtDay(block.last_day) + '</span><span><span class="sw-box" style="background:#D5E4E4;border:1px solid #6E9AA0"></span>Rest of that ' + w + '</span><span><span class="sw-box" style="background:#BF2F6A"></span>This ' + w + ' so far: ' + nowText + '</span>'
      : '<span><span class="sw-box" style="background:#BF2F6A"></span>' + esc(seasonName(block, fam).replace(/^The /, '')) + ': ' + nowText + '</span><span><span class="sw-box" style="background:#D5E4E4;border:1px solid #6E9AA0"></span>Earlier ' + w + 's</span>') +
      (c.typical != null ? '<span><span class="sw-dash" style="border-top-color:#13272D"></span>Typical ' + w + ' total: ' + fmt(c.typical, m.dec) + '</span>' : '');
    note.hidden = false;
    note.textContent = (fam === 'chill' ? 'Each bar is one winter, Sept 1 to Apr 30, labeled by the year it ended.' : 'Each bar is one season, Jan 1 to Oct 31.') +
      ' Only complete ' + w + 's are shown, so a station with a shorter or broken record shows fewer bars. Touch or point at a bar for its numbers.' +
      (yearChoices(block, m.key).length > 1 && !lateStart(block, fam) ? ' To draw one of them against ' + (fam === 'chill' ? shownName(block, fam) : 'the ' + block.season + ' season') + ', or two of them against each other, go to This season and use the Season and Compare with menus.' : '');
  } else {
    var late = lateStart(block, fam), nm = late ? null : normalOf(block, m.key);
    // Two seasons are drawn: the main one (this season, unless the reader picks a past one) and one to hold it
    // against (the newest other season, unless the reader picks). Past seasons come from a file of their own.
    var choices = late ? [] : yearChoices(block, m.key), lastName = block.last && block.last[m.key] ? block.last.season : '';
    var curveOf = function (season) {
      var hit = curves && curves.id === st.id && curves.model === m.key ? (curves.seasons || []).filter(function (x) { return x.season === season; })[0] : null;
      return hit && hit.values && hit.values.length === KEYS[fam].length ? { season: season, values: hit.values } : null;
    };
    var others = function (not) { return choices.filter(function (p) { return p.season !== not; }); };
    var wantShow = state[fam + 'Show'], wantYear = state[fam + 'Year'], missed = false;
    var mainName = choices.length > 1 && wantShow && choices.some(function (p) { return p.season === wantShow; }) ? wantShow : '';
    var rest = others(mainName);
    var otherName = wantYear && rest.some(function (p) { return p.season === wantYear; }) ? wantYear : (rest[0] ? rest[0].season : '');
    if ((wantShow && !mainName) || (wantYear && otherName !== wantYear)) {      // a year this station does not have: back to the plain view
      if (wantShow && !mainName) state[fam + 'Show'] = '';
      if (wantYear && otherName !== wantYear) state[fam + 'Year'] = '';
      saveState();
    }
    // the last season is in the station file as well; beside a past season it is taken from the year file, so that it is named by its years
    var main = mainName ? curveOf(mainName) : null, picked = otherName && (mainName || otherName !== lastName) ? curveOf(otherName) : null;
    if ((mainName && !main) || (otherName && otherName !== lastName && !picked)) {
      missed = true; mainName = ''; main = null; picked = null; rest = choices; otherName = lastName;       // the file could not be had
    } else if (!mainName && otherName === lastName && wantYear) { state[fam + 'Year'] = ''; saveState(); }    // the plain view needs no file next time
    var ssel = $('show'), ysel = $('yr');
    $('yr-row').hidden = choices.length < 2;
    ssel.innerHTML = '<option value="">' + esc(block.in_progress ? 'This ' + w + ' (' + block.season + ')' : yearName(fam, block.season, false, true)) + '</option>' +
      choices.map(function (p) { return '<option value="' + esc(p.season) + '">' + esc(yearName(fam, p.season, false, true)) + '</option>'; }).join('');
    ssel.value = mainName;
    ysel.innerHTML = rest.map(function (p) {
      var isLast = p.season === lastName;
      // "last season" is only said while the season on show is running: in November the 2026 season is over, and "last season" could mean either
      var label = isLast && block.in_progress && lastIsPrevious(block) ? 'Last ' + w + ' (' + p.season + ')' : yearName(fam, p.season, false, true);
      return '<option value="' + esc(p.season) + '">' + esc(label) + '</option>';
    }).join('');
    ysel.value = otherName;
    $('show-sw').className = 'sw-line' + (mainName ? ' past' : '');

    c = chartSeason(block, m, fam, picked, main);
    shown.main = main; shown.other = picked; shown.otherName = late ? '' : otherName; shown.late = late;
    head.textContent = mainName ? headlineTwoYears(block, m, fam, mainName, otherName) : headlineSeason(block, m, fam);
    box.innerHTML = c.svg; attachReadout(box, c);
    keys.className = 'keys';
    // each drawn season with its own numbers: a past one at its end, and by today's date beside the season in progress
    var solid = '<span>' + swLine(NOW_INK) + (fam === 'chill' && block.in_progress ? 'This winter' : esc(yearName(fam, block.season, false, true))) + ': ' + nowText + '</span>', dashed = '';
    if (mainName) {
      var pm = pastOf(block, mainName), mt = pm && pm.total ? pm.total[m.key] : null;
      solid = '<span>' + swLine(PAST_INK) + esc(yearName(fam, mainName, false, true)) + (mt != null ? ': ' + fmt(mt, m.dec) + ' ' + m.long + ' in all' : '') + '</span>';
    }
    if (!late && otherName && (picked || (block.last && block.last[m.key]))) {
      var po = pastOf(block, otherName), nums = [];
      if (!mainName && po && block.in_progress && po.todate && po.todate[m.key] != null) nums.push(fmt(po.todate[m.key], m.dec) + ' by ' + fmtDay(block.last_day));
      if (po && po.total && po.total[m.key] != null) nums.push(fmt(po.total[m.key], m.dec) + ' in all');
      dashed = '<span>' + swLine(CMP_INK, true) + esc(yearName(fam, otherName, otherName === lastName && !mainName && block.in_progress && lastIsPrevious(block), true)) + (nums.length ? ': ' + nums.join(', ') : '') + '</span>';
    }
    keys.innerHTML = solid + dashed +
      (nm ? '<span><span class="sw-band"></span>Normal range, last ' + block.normal.seasons + ' ' + w + 's</span><span><span class="sw-mid"></span>Middle of that range</span>' : '');
    var bits = [];
    if (missed) bits.push('Past ' + w + 's could not be loaded, so ' + (fam === 'chill' ? shownName(block, fam) + ' is drawn against ' + (block.in_progress ? 'last winter' : 'the one before') : 'the ' + block.season + ' season is drawn against the last one') + '. Check your connection and pick again.');
    if (late) bits.push('The count began ' + fmtDay(block.first_day) + ', when this station started reporting again, so last ' + w + ' and the normal range are not drawn.');
    if (m.low) bits.push('Counted from the lowest point of the season, the usual way to read this model where autumn is warm.');
    if (!block.in_progress) bits.push(fam === 'heat' ? 'The ' + block.season + ' season is over. The next count starts on Jan 1.' : 'Winter ' + block.season + ' is over. The next count starts on Sept 1.');
    if (bits.length) { note.hidden = false; note.textContent = bits.join(' '); }
  }

  var allBox = $('all-box'), allBtn = $('all-btn');
  allBox.hidden = !state.all; allBtn.setAttribute('aria-expanded', String(state.all));
  allBtn.textContent = state.all ? 'Hide all models' : 'Show all models';
  if (state.all) allBox.innerHTML = allModelsTable(st, block, fam);
  $('all-dl').hidden = !state.all;
  draw.current = { st: st, file: file, fam: fam, m: m, shown: shown };
}

// ---------- the map and the lists ----------
function renderMap() {
  var b = state.view === 'compare' ? cmpId() : null, html = '';
  LIST.forEach(function (s) {
    var xy = mapXY(s.lat, s.lon), ex = EXTRA[s.id] || { label: s.map_name, side: 'right' }, on = s.id === state.sel, isB = s.id === b;
    var pos = 'left:' + r1(xy[0]) + '%;top:' + r1(xy[1]) + '%';
    html += '<span class="lab' + (on ? ' on' : (isB ? ' b' : '')) + '" aria-hidden="true" style="' + pos + '">' + esc(ex.label) + '</span>';
    html += '<button type="button" class="dot' + (s.kind === 'daily' ? ' daily' : '') + (on ? ' on' : (isB ? ' b' : '')) + '" data-id="' + esc(s.id) + '" aria-label="' + esc(s.map_name) + '" aria-pressed="' + on + '" style="' + pos + '"><i></i></button>';
  });
  if (renderMap.you) { var p = mapXY(renderMap.you[0], renderMap.you[1]); html += '<span class="you" aria-hidden="true" style="left:' + r1(p[0]) + '%;top:' + r1(p[1]) + '%"></span>'; }
  $('map-dots').innerHTML = html;
  placeNames();
}
// Stations come and go on the map by themselves, so every name looks for its own place: its usual side
// if that is free, or else the first side where it touches no dot, no other name and no edge. The words
// printed on the map (states, sea) are avoided too, but touching one of those is the lesser evil.
function placeNames() {
  var map = $('map').getBoundingClientRect();
  if (!map.width) return;
  function list(sel) { return [].slice.call($('map').querySelectorAll(sel)); }
  function box(el, trim) { var r = el.getBoundingClientRect(); return [r.left - map.left, r.top - map.top + trim, r.right - map.left, r.bottom - map.top - trim]; }
  function shared(a, b) { return Math.max(0, Math.min(a[2], b[2]) - Math.max(a[0], b[0])) * Math.max(0, Math.min(a[3], b[3]) - Math.max(a[1], b[1])); }
  var dots = list('#map-dots .dot i').map(function (d) { var r = box(d, 0); return [r[0] - 1, r[1] - 1, r[2] + 1, r[3] + 1]; });
  var words = list('.geo, .sea').map(function (w) { return box(w, 2); });
  var names = list('#map-dots .lab').map(function (lab, i) {
    var ex = EXTRA[LIST[i].id] || { side: 'right' }, usual = (SMALL.matches && ex.phone) || ex.side;
    return { lab: lab, dot: dots[i], picked: /\b(on|b)\b/.test(lab.className), w: lab.offsetWidth, h: lab.offsetHeight, r: null, side: '',
      sides: [usual].concat(Object.keys(SIDE).filter(function (k) { return k !== usual; })) };
  }).sort(function (a, b) { return b.picked - a.picked; });               // the picked stations choose first
  function push(n, k) { var s = SIDE[k], more = Math.max(0, (n.dot[2] - n.dot[0]) / 2 - 7 - (n.sides[0] === k ? 3 : 0)); return [s[2] + more * Math.sign(s[2]), s[3] + (s[2] ? 0 : more * Math.sign(s[3]))]; }
  function where(n, k) { var s = SIDE[k], q = push(n, k), l = (n.dot[0] + n.dot[2]) / 2 + s[0] * n.w + q[0], t = (n.dot[1] + n.dot[3]) / 2 + s[1] * n.h + q[1]; return [l, t + 3, l + n.w, t + n.h - 3]; }
  function clash(n, r) {
    var c = 0;
    dots.forEach(function (d) { c += 4 * shared(r, d); });
    names.forEach(function (o) { if (o !== n && o.r) c += 4 * shared(r, o.r); });
    words.forEach(function (w) { c += shared(r, w); });
    return c + 4 * n.h * (Math.max(0, 2 - r[0]) + Math.max(0, r[2] - map.width + 2)) + 4 * n.w * (Math.max(0, -r[1]) + Math.max(0, r[3] - map.height));
  }
  // a second and third look lets an early name step aside for a later one that found no room
  for (var look = 0, left = 1; look < 4 && left > 0; look++) {
    left = 0;
    names.forEach(function (n) {
      var least = Infinity;
      n.sides.forEach(function (k) { if (least === 0) return; var r = where(n, k), c = clash(n, r); if (c < least) { least = c; n.side = k; n.r = r; } });
      left += least;
    });
  }
  names.forEach(function (n) { var s = SIDE[n.side], q = push(n, n.side); n.lab.style.transform = 'translate(calc(' + s[0] * 100 + '% + ' + r1(q[0]) + 'px), calc(' + s[1] * 100 + '% + ' + r1(q[1]) + 'px))'; });
}
function stationOptions() {
  var html = '';
  Object.keys(STATES).forEach(function (code) {
    var group = LIST.filter(function (s) { return s.state === code; });
    if (group.length) html += '<optgroup label="' + STATES[code] + '">' + group.map(function (s) { return '<option value="' + esc(s.id) + '">' + esc(plainName(s)) + '</option>'; }).join('') + '</optgroup>';
  });
  return html;
}
function pick(id) {
  if (!BYID[id]) return;
  if (state.view === 'compare' && id === cmpId()) state.cmp = state.sel;   // picking the second station swaps the two
  state.sel = id;
  render();
}

// ---------- find the nearest station ----------
var PLACES = null;
function loadPlaces() {
  if (!PLACES) {
    PLACES = getJSON('assets/places.json', '').then(function (p) {
      var list = $('place-list');
      if (list && !list.children.length) list.innerHTML = p.towns.map(function (t) { return '<option value="' + esc(t[0] + ', ' + t[1]) + '"></option>'; }).join('');
      return p;
    });
    PLACES.catch(function () { PLACES = null; });
  }
  return PLACES;
}
function norm(s) { return s.toLowerCase().replace(/[.'\u2019]/g, '').replace(/\s+/g, ' ').trim(); }
function findPlace(p, text) {
  var t = text.trim(), zip = t.match(/^\d{5}$/);
  if (zip) return p.zips[t] ? { name: 'ZIP code ' + t, at: p.zips[t] } : { miss: 'ZIP code ' + t + ' is outside the area this page covers, or is not a ZIP code of a place. Try the town name.' };
  var mm = t.match(/^(.*?)[,\s]+(RI|CT|MA)$/i), name = norm(mm ? mm[1] : t), stWant = mm ? mm[2].toUpperCase() : null;
  if (!name) return { miss: 'Type a town or a 5-digit ZIP code.' };
  var exact = p.towns.filter(function (x) { return norm(x[0]) === name && (!stWant || x[1] === stWant); });
  var hits = exact.length ? exact : p.towns.filter(function (x) { return norm(x[0]).indexOf(name) === 0 && (!stWant || x[1] === stWant); });
  if (!hits.length) return { miss: 'No town called \u201C' + t + '\u201D in this area. Check the spelling or try your ZIP code.' };
  if (!exact.length && hits.length > 1) return { choose: hits.slice(0, 6) };
  return { name: hits[0][0] + ', ' + hits[0][1], at: [hits[0][2], hits[0][3]], also: hits.slice(1, 4) };
}
function nearest(at) {
  var best = null;
  LIST.forEach(function (s) { var d = miles(at, [s.lat, s.lon]); if (!best || d < best.d) best = { s: s, d: d }; });
  return best;
}
function showFound(html) { var el = $('found'); el.hidden = false; el.innerHTML = html; }
function placeButtons(list) { return list.map(function (x) { return '<button type="button" data-place="' + esc(x[0] + ', ' + x[1]) + '">' + esc(x[0] + ', ' + x[1]) + '</button>'; }).join(', '); }
function runFind(text) {
  showFound('Looking\u2026');
  loadPlaces().then(function (p) {
    var r = findPlace(p, text);
    if (r.miss) { showFound(esc(r.miss)); return; }
    if (r.choose) { showFound('Which one? ' + placeButtons(r.choose)); return; }
    var n = nearest(r.at);
    if (!n) return;
    renderMap.you = r.at;
    $('you-key').hidden = false; $('you-name').textContent = r.name;
    var d = n.d < 1 ? 'under a mile' : Math.round(n.d) + ' ' + plural(Math.round(n.d), 'mile', 'miles');
    showFound('Nearest station to ' + esc(r.name) + ': <strong>' + esc(n.s.map_name) + '</strong>, ' + d + ' away.' +
      (n.d > CFG.farMiles ? ' That is far enough that your site may run differently.' : '') +
      (r.also && r.also.length ? ' Did you mean ' + placeButtons(r.also) + '?' : ''));
    pick(n.s.id);
  }).catch(function () { showFound('The list of towns could not be loaded. Choose a station on the map or from the list.'); });
}

// ---------- download ----------
// On the published page this is an ordinary browser download. Inside a Claude preview a page cannot start a
// download itself: the viewer saves the file, and usually asks the person first.
var inClaude = !!(window.claude && typeof window.claude.use === 'function'), downloads = null, askedDownloads = null;
if (inClaude) {
  try { askedDownloads = Promise.resolve(window.claude.use('downloads')).then(function (d) { downloads = d || null; return downloads; }, function () { return null; }); }
  catch (e) { askedDownloads = Promise.resolve(null); }
}
// Two kinds of file. The button under the chart saves the numbers behind the chart as it stands: the model, the
// seasons or stations picked, the normal range (csvChart). The button under the table of all models saves
// every model for the station's current season, one row a day (csvFor).
function todayLocal() { var now = new Date(); return now.getFullYear() + '-' + ('0' + (now.getMonth() + 1)).slice(-2) + '-' + ('0' + now.getDate()).slice(-2); }   // the reader's own calendar day
function plainText(t) { return String(t).replace(/\u00A0/g, ' ').replace(/\s?\u00B0\s?F/g, ' F').replace(/[^\x20-\x7E]/g, ''); }   // the files stay plain ASCII, which every spreadsheet reads the same way
function cell(v) { return v == null ? '' : v; }
// the model's name for a file heading: the degree day models say their base and their method
function csvModel(m) {
  var g = /^gdd(\d+)(avg)?$/.exec(m.key);
  return g ? 'Growing degree days, base ' + g[1] + ' F, ' + (g[2] ? 'average method' : 'single sine method') : m.opt;
}
// a season counted from later than its first day (a station that began or came back after it) says so
function lateNote(block, fam, name) {
  return KIDX[fam][block.first_day.slice(5)] > 0 ? ' At this station the count of ' + name + ' began ' + block.first_day + '.' : '';
}
function leapSeason(fam, season) { var y = fam === 'chill' ? +String(season).slice(0, 4) + 1 : +season; return (y % 4 === 0 && y % 100 !== 0) || y % 400 === 0; }
// the closing lines of every heading: where the temperatures come from, who computed, how to cite, how fresh
function csvFoot(pairs, fam, today) {
  var two = pairs.length > 1, labels = [];
  pairs.forEach(function (p) { if (labels.indexOf(p.file.source.label) < 0) labels.push(p.file.source.label); });
  var dailies = pairs.filter(function (p) { return p.st.kind === 'daily'; }).map(function (p) { return p.st.map_name; });
  var out = pairs.map(function (p) { return '# Source of the temperatures' + (two ? ' at ' + p.st.map_name : '') + ': ' + p.file.source.label + ', ' + p.file.station_name + '. ' + p.file.source.url; });
  out.push('# Computed by the Villouta Lab chill and growing degree day tracker, University of Rhode Island. https://github.com/villoutalab/chill-tracker');
  out.push('# How to cite: Villouta Lab chill and growing degree day tracker (' + today.slice(0, 4) + '), ' + pairs.map(function (p) { return p.st.map_name; }).join(' and ') + '. Temperatures from ' + labels.join(' and ') + '. Retrieved ' + today + '.');
  out.push('# Data through ' + pairs.map(function (p) { return p.file[fam].last_day + (two ? ' (' + p.st.map_name + ')' : ''); }).join(' and ') + '; code version ' + pairs[0].file.code_version + '. Days run midnight to midnight Eastern Standard Time.' +
    (dailies.length ? ' ' + dailies.join(' and ') + ': a daily station, so hourly models are estimates from the daily high and low.' : ''));
  return out.map(plainText);
}
function csvSeason(cur, today) {
  var st = cur.st, file = cur.file, fam = cur.fam, m = cur.m, block = file[fam], sh = cur.shown, w = seasonWord(fam), n = KEYS[fam].length;
  var col = function (season) { return w + '_' + season; }, say = function (season) { return fam === 'chill' ? 'winter ' + season : 'the ' + season + ' season'; };
  var aName = sh.main ? sh.main.season : block.season, live = !sh.main && block.in_progress;
  var bName = sh.late ? '' : (sh.otherName || ''), nm = sh.late ? null : normalOf(block, m.key);
  var a = sh.main ? ptsOf(sh.main.values, fam) : ptsThis(block, m.key, fam);
  var b = !bName ? [] : (sh.other ? ptsOf(sh.other.values, fam) : ptsLast(block, m.key, fam));
  if (!b.length) bName = '';
  var feb29 = KIDX[fam]['02-29'], A = {}, B = {};
  a.forEach(function (p) { A[p[0]] = p[1]; }); b.forEach(function (p) { B[p[0]] = p[1]; });
  if (sh.main && !leapSeason(fam, aName)) delete A[feb29];      // the year files carry Feb 28 over a Feb 29 that did not exist
  if (bName && !leapSeason(fam, bName)) delete B[feb29];
  var head = [
    '# ' + csvModel(m) + ', running total by day: ' + st.map_name + ' (' + file.station_name + ')',
    '# In this file: ' + say(aName) + (live ? ' (in progress, through ' + block.last_day + ')' : '') + (bName ? ' and ' + say(bName) : '') +
      (nm ? ', with the normal range. Normal: the middle (normal_middle) and the 10th to 90th percentile (normal_low, normal_high) of the ' + block.normal.seasons + ' complete ' + w + 's on record between ' + block.normal.first + ' and ' + block.normal.last : '') + '.',
    '# Values: ' + m.long + ', running total since ' + (fam === 'chill' ? 'Sept 1' : 'Jan 1') + ' of each ' + w + '.' + (m.low ? ' Counted from the lowest point of the season.' : '') +
      (sh.main ? '' : lateNote(block, fam, say(aName))) + ' An empty cell: no value for that day.'
  ].map(plainText).concat(csvFoot([{ st: st, file: file }], fam, today));
  var lines = [['month', 'day', col(aName)].concat(bName ? [col(bName)] : []).concat(nm ? ['normal_low', 'normal_middle', 'normal_high'] : []).join(',')];
  for (var i = 0; i < n; i++) {
    var key = KEYS[fam][i];
    if (A[i] == null && B[i] == null && !(nm && nm.p50[i] != null && i !== feb29)) continue;
    var row = [+key.slice(0, 2), +key.slice(3), cell(A[i])];
    if (bName) row.push(cell(B[i]));
    if (nm) row.push(cell(nm.p10[i]), cell(nm.p50[i]), cell(nm.p90[i]));
    lines.push(row.join(','));
  }
  return { name: st.id + '_' + m.csv + '_' + aName + (bName ? '_vs_' + bName : '') + '.csv', text: head.concat(lines).join('\n') + '\n',
    what: st.map_name + ': ' + m.long + ' day by day, ' + say(aName) + (bName ? ' and ' + say(bName) : '') + (nm ? ', with the normal range' : '') };
}
function csvYears(cur, today) {
  var st = cur.st, file = cur.file, fam = cur.fam, m = cur.m, block = file[fam], w = seasonWord(fam), live = block.in_progress;
  var past = usablePast(block, m.key), now = latest(block, m.key), totals = past.map(function (p) { return p.total[m.key]; }), typical = totals.length >= 3 ? median(totals) : null;
  var by = 'total_by_' + fmtDay(block.last_day).toLowerCase().replace(/\s+/g, '_');
  var head = [
    '# ' + csvModel(m) + ', one row for each complete ' + w + ': ' + st.map_name + ' (' + file.station_name + ')',
    '# Values: ' + m.long + '. ' + (fam === 'chill' ? 'Winters run Sept 1 to Apr 30 and are named by both years.' : 'Seasons run Jan 1 to Oct 31.') + (m.low ? ' Counted from the lowest point of the season.' : '') +
      ' Only complete ' + w + 's are listed, as on the chart.',
    live ? '# ' + by + ': the running total on ' + fmtDay(block.last_day) + ' of each ' + w + ', the latest day of this ' + w + '. The last row is this ' + w + ' so far, through ' + block.last_day + '.'
         : '# The last row is ' + (fam === 'chill' ? 'winter ' + block.season : 'the ' + block.season + ' season') + ', the latest one.' + lateNote(block, fam, 'that ' + w)
  ];
  if (typical != null) head.push('# Typical ' + w + ' total, the middle of these ' + totals.length + ' ' + w + 's: ' + Math.round(typical * 100) / 100);
  head = head.map(plainText).concat(csvFoot([{ st: st, file: file }], fam, today));
  var lines = [[w].concat(live ? [by] : []).concat([w + '_total']).join(',')];
  past.forEach(function (p) { lines.push([p.season].concat(live ? [cell(p.todate ? p.todate[m.key] : null)] : []).concat([cell(p.total[m.key])]).join(',')); });
  lines.push([block.season].concat(live ? [cell(now), ''] : [cell(now)]).join(','));
  return { name: st.id + '_' + m.csv + '_by_' + w + '.csv', text: head.concat(lines).join('\n') + '\n', what: st.map_name + ': ' + m.long + ', one row for each ' + w };
}
function csvCompare(cur, today) {
  var st = cur.st, file = cur.file, fam = cur.fam, m = cur.m, a = file[fam], sh = cur.shown, st2 = sh.st2, file2 = sh.file2;
  var b = st2 && file2 && file2[fam] && file2[fam].dates && file2[fam].dates.length ? file2[fam] : null;
  var A = {}, B = {}, D = {}, pairs = [{ st: st, file: file }].concat(b ? [{ st: st2, file: file2 }] : []);
  ptsThis(a, m.key, fam).forEach(function (p) { A[p[0]] = p[1]; });
  if (b) { ptsThis(b, m.key, fam).forEach(function (p) { B[p[0]] = p[1]; }); b.dates.forEach(function (d) { var i = KIDX[fam][d.slice(5)]; if (i != null) D[i] = d; }); }
  a.dates.forEach(function (d) { var i = KIDX[fam][d.slice(5)]; if (i != null) D[i] = d; });
  var where = fam === 'chill' ? 'winter ' + a.season : 'the ' + a.season + ' season';
  var head = [
    '# ' + csvModel(m) + ', running total by day, ' + where + ': ' + pairs.map(function (p) { return p.st.map_name; }).join(' and '),
    '# Values: ' + m.long + ', running total since ' + (fam === 'chill' ? 'Sept 1' : 'Jan 1') + '.' + (m.low ? ' Counted from the lowest point of the season.' : '') +
      pairs.map(function (p) { return lateNote(p.file[fam], fam, where).replace('At this station', 'At ' + p.st.map_name); }).join('') + ' An empty cell: no value for that day.',
    '# Columns: ' + pairs.map(function (p) { return p.st.id + ' = ' + p.st.map_name + ' (' + p.file.station_name + ')'; }).join('; ') + '.'
  ].map(plainText).concat(csvFoot(pairs, fam, today));
  var lines = [['date', st.id].concat(b ? [st2.id] : []).join(',')];
  Object.keys(D).map(Number).sort(function (x, y) { return x - y; }).forEach(function (i) {
    if (A[i] == null && B[i] == null) return;
    lines.push([D[i], cell(A[i])].concat(b ? [cell(B[i])] : []).join(','));
  });
  return { name: st.id + (b ? '_vs_' + st2.id : '') + '_' + m.csv + '_' + a.season + '.csv', text: head.concat(lines).join('\n') + '\n',
    what: m.long + ' day by day, ' + pairs.map(function (p) { return p.st.map_name; }).join(' and ') };
}
function csvChart(cur) {
  var today = todayLocal();
  return cur.shown.view === 'years' ? csvYears(cur, today) : cur.shown.view === 'compare' ? csvCompare(cur, today) : csvSeason(cur, today);
}
function csvFor(st, file, fam) {
  var block = file[fam], ok = allowed(fam, [st.id]), M = models(fam), today = todayLocal();
  var cols = ok.map(function (id) { return M[id]; }), extra = [];
  if (fam === 'chill' && st.kind !== 'daily') { extra = [{ key: 'utah', csv: 'utah_units_from_sept_1' }, { key: 'nc', csv: 'north_carolina_units_from_sept_1' }]; }
  if (fam === 'heat') ['gdd32avg', 'gdd40avg', 'gdd43avg', 'gdd45avg'].forEach(function (k) { if (block.this[k]) extra.push({ key: k, csv: 'gdd_base' + k.slice(3, 5) + '_average' }); });
  cols = cols.concat(extra).filter(function (c) { return block.this[c.key]; });
  var head = [
    '# ' + (fam === 'chill' ? 'Winter chill' : 'Heat') + ', running totals by day, season ' + block.season + ': ' + st.map_name + ' (' + file.station_name + ')',
    '# Source of the temperatures: ' + file.source.label + '. ' + file.source.url,
    '# Computed by the Villouta Lab chill and growing degree day tracker, University of Rhode Island. https://github.com/villoutalab/chill-tracker',
    '# How to cite: Villouta Lab chill and growing degree day tracker (' + today.slice(0, 4) + '), ' + st.map_name + '. Temperatures from ' + file.source.label + '. Retrieved ' + today + '.',
    '# Data through ' + block.last_day + '; code version ' + file.code_version + '. Days run midnight to midnight Eastern Standard Time.' + (st.kind === 'daily' ? ' Daily station: hourly models are estimates from the daily high and low.' : '')
  ];
  var hasT = fam === 'heat' && block.tmax_f && block.tmin_f;
  var lines = [['date'].concat(cols.map(function (c) { return c.csv; })).concat(hasT ? ['high_F', 'low_F'] : []).join(',')];
  block.dates.forEach(function (d, j) {
    var row = [d].concat(cols.map(function (c) { var v = block.this[c.key][j]; return v == null ? '' : v; }));
    if (hasT) row.push(block.tmax_f[j] == null ? '' : block.tmax_f[j], block.tmin_f[j] == null ? '' : block.tmin_f[j]);
    lines.push(row.join(','));
  });
  return { name: st.id + '_' + fam + '_' + block.season + '_daily.csv', text: head.concat(lines).join('\n') + '\n', what: st.map_name + ', every model, one row a day' };
}
// kind 'all': every model for the current season (the button under the table of all models); otherwise the chart as it stands
function download(kind) {
  var cur = draw.current, msg = $(kind === 'all' ? 'dl-all-msg' : 'dl-msg');
  var say = function (t) { msg.hidden = false; msg.textContent = t; };
  if (!cur || !cur.file[cur.fam]) { say('There are no numbers to save for this station.'); return; }
  var f = kind === 'all' ? csvFor(cur.st, cur.file, cur.fam) : csvChart(cur), what = f.name + ' (' + f.what + ')';
  var noSave = 'This preview cannot save files. The download works on the published page.';
  var viaViewer = function (d) {   // called straight from the click, so the viewer can save without asking where it allows that
    say('Saving ' + what + '.');
    Promise.resolve().then(function () { return d.save({ filename: f.name, data: f.text }); }).then(
      function () { say('Saved ' + what + '.'); },
      function (err) {
        var code = err && err.code;
        say(code === 'declined' ? 'Nothing was saved.' : code === 'rate_limited' ? 'A save is already waiting for your answer. Answer it, then try again.' : 'The file could not be saved in this view.');
      });
  };
  if (!inClaude) {
    var a = document.createElement('a');
    a.href = URL.createObjectURL(new Blob([f.text], { type: 'text/csv;charset=utf-8' }));
    a.download = f.name; document.body.appendChild(a); a.click(); a.remove();
    setTimeout(function () { URL.revokeObjectURL(a.href); }, 4000);
    say('Saving ' + what + '.');
  } else if (downloads && downloads.save) viaViewer(downloads);
  else {
    var late = false, timer = setTimeout(function () { late = true; say(noSave); }, 5000);
    say('Getting the file ready.');
    askedDownloads.then(function (d) { if (late) return; clearTimeout(timer); if (d && d.save) viaViewer(d); else say(noSave); });
  }
}

// ---------- start ----------
function start(saved) {
  loadState(saved);
  if (/[?&]embed=1/.test(location.search)) document.documentElement.classList.add('embed');
  getJSON('stations.json').then(function (idx) {
    INDEX = idx;
    LIST = idx.stations.filter(function (s) { return CFG.hidden.indexOf(s.id) < 0 && !(CFG.hideSilent && s.status && s.status.level === 'grey'); });
    BYID = {}; LIST.forEach(function (s) { BYID[s.id] = s; });
    if (!LIST.length) throw new Error('no stations');
    if (!BYID[state.sel]) state.sel = BYID[CFG.first] ? CFG.first : LIST[0].id;
    // The files are renewed twice a day. When that stops, nothing in them can say so: the page has to notice by itself.
    var ran = Date.parse(idx.updated), old = $('old-note');
    OLD = !isNaN(ran) && Date.now() - ran > CFG.oldAfterDays * 864e5 ? 'Not updated since ' + fmtDay(idx.updated.slice(0, 10)) : '';
    old.hidden = !OLD;
    if (OLD) $('old-text').textContent = 'The daily update last ran on ' + fmtDay(idx.updated.slice(0, 10), true) + '. Everything below is right up to ' + fmtDay(idx.data_through) + ' and catches up by itself once the updates run again.';
    if (state.tab !== 'chill' && state.tab !== 'heat') {
      var month = +idx.data_through.slice(5, 7);
      state.tab = month >= 4 && month <= 10 ? 'heat' : 'chill';     // heat opens first from April to October
    }
    if (['season', 'years', 'compare'].indexOf(state.view) < 0) state.view = 'season';
    $('hero-eyebrow').textContent = 'Grower tools \u00B7 Data through ' + fmtDay(idx.data_through, true);
    $('count-line').textContent = LIST.length + ' stations in Rhode Island, Connecticut and Massachusetts';
    var opts = stationOptions();
    $('station').innerHTML = opts; $('cmp-a').innerHTML = opts; $('cmp-b').innerHTML = opts;
    render();
  }).catch(function () {
    $('st-name').textContent = 'The numbers could not be loaded';
    $('load-msg').innerHTML = 'The page could not reach today\u2019s data. Check your connection, then <button type="button" class="btn" id="reload">Try again</button>';
    $('reload').addEventListener('click', function () { cache = {}; start(); });
  });
}

$('map-dots').addEventListener('click', function (ev) { var b = ev.target.closest('button[data-id]'); if (b) pick(b.getAttribute('data-id')); });
$('station').addEventListener('change', function (ev) { pick(ev.target.value); });
$('cmp-a').addEventListener('change', function (ev) { pick(ev.target.value); });
$('cmp-b').addEventListener('change', function (ev) {
  var v = ev.target.value;
  if (v === state.sel) { state.sel = cmpId(); state.cmp = v; } else state.cmp = v;
  render();
});
$('tab-chill').addEventListener('click', function () { state.tab = 'chill'; render(); });
$('tab-heat').addEventListener('click', function () { state.tab = 'heat'; render(); });
['season', 'years', 'compare'].forEach(function (v) { $('view-' + v).addEventListener('click', function () { state.view = v; render(); }); });
$('model').addEventListener('change', function (ev) { if (state.tab === 'chill') state.chillModel = ev.target.value; else state.heatModel = ev.target.value; render(); });
$('show').addEventListener('change', function (ev) { state[state.tab + 'Show'] = ev.target.value; render(); });
$('yr').addEventListener('change', function (ev) { state[state.tab + 'Year'] = ev.target.value; render(); });
$('all-btn').addEventListener('click', function () { state.all = !state.all; render(); });
$('dl-btn').addEventListener('click', function () { download('chart'); });
$('dl-all').addEventListener('click', function () { download('all'); });
$('find-form').addEventListener('submit', function (ev) { ev.preventDefault(); var t = $('place').value; if (t.trim()) runFind(t); });
$('place').addEventListener('focus', function () { loadPlaces().catch(function () {}); }, { once: true });
$('found').addEventListener('click', function (ev) { var b = ev.target.closest('button[data-place]'); if (b) { $('place').value = b.getAttribute('data-place'); runFind(b.getAttribute('data-place')); } });

// the map changes its size while the page fills up and with the window, and the names change width when the web fonts arrive
var mapWait = 0;
function mapAgain() { if (LIST.length && !mapWait) mapWait = window.requestAnimationFrame(function () { mapWait = 0; placeNames(); }); }
if (window.ResizeObserver) new ResizeObserver(mapAgain).observe($('map')); else window.addEventListener('resize', mapAgain);
if (document.fonts && document.fonts.addEventListener) document.fonts.addEventListener('loadingdone', mapAgain);

var hot = window.claude && window.claude.hot;
if (hot && typeof hot.snapshot === 'function') { try { hot.snapshot(function () { return state; }); } catch (e) { /* preview only */ } }
if (hot && typeof hot.ready === 'function') hot.ready(start); else start(hot && hot.data ? hot.data : {});
})();
