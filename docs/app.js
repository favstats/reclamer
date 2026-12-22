/* Political Ad Spend Tracker: loads data/ads.json and drives the filters.
   Every view is computed from `state`, and `state` is kept in the URL. */
(() => {
  'use strict';

  const SOURCES = {
    pr: { name: 'politiekereclame.nl', unit: ['campaign', 'campaigns'] },
    ster: { name: 'Ster', unit: ['campaign', 'campaigns'] },
    dpg: { name: 'DPG Media', unit: ['ad', 'ads'] },
  };
  const PARTIES = {
    VVD: 'VVD', D66: 'D66', PRO: 'GroenLinks-PvdA (PRO)', CDA: 'CDA', PVV: 'PVV', SP: 'SP', FvD: 'Forum voor Democratie',
    CU: 'ChristenUnie', SGP: 'SGP', 'CU-SGP': 'ChristenUnie-SGP joint lists', PvdD: 'Partij voor de Dieren', JA21: 'JA21', Volt: 'Volt',
    DENK: 'DENK', BBB: 'BBB', '50PLUS': '50PLUS', NSC: 'NSC', BIJ1: 'BIJ1',
  };
  const OTHERS = { local: 'Local and smaller parties', gov: 'Councils and public bodies', org: 'Organisations and others' };
  const WHO = { ...PARTIES, ...OTHERS };
  const ELECTIONS = {
    tk25: { name: 'Parliament 2025', phrase: 'the 2025 parliamentary elections', long: 'Parliamentary elections 2025' },
    gr26: { name: 'Municipal 2026', phrase: 'the 2026 municipal elections', long: 'Municipal elections 2026' },
    ps27: { name: 'Provincial 2027', phrase: 'the 2027 provincial elections', long: 'Provincial elections 2027' },
    gen: { name: 'Other topics', phrase: 'other political topics', long: 'Other policy and social topics' },
  };
  const CHANNELS = {
    pr: { tv: 'TV', radio: 'Radio and podcasts', daily: 'Daily newspapers', local: 'Local papers', mag: 'Magazines', outdoor: 'Outdoor', online: 'Online display', other: 'Other' },
    ster: { tv: 'TV', radio: 'Radio', display: 'Online display', video: 'Online video' },
    dpg: { print: 'Print', digital: 'Digital' },
  };
  const VOTES = [['2025-10-29', 'Parliament'], ['2026-03-18', 'Municipal'], ['2027-03-17', 'Provincial']];
  const PRESETS = [
    ['Run-up to the 2025 parliamentary elections', '2025-10-01', '2025-10-29'],
    ['Run-up to the 2026 municipal elections', '2026-02-01', '2026-03-18'],
    ['After the municipal elections', '2026-03-19', null],
    ['Last 30 days', -30, 0],
  ];
  const PAGE = 25;
  const DAY = 864e5;

  // --- helpers -------------------------------------------------------------
  const $ = (id) => document.getElementById(id);
  const esc = (s) => String(s ?? '').replace(/[&<>"']/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c]);
  const int = new Intl.NumberFormat('en-GB', { maximumFractionDigits: 0 });
  const euro = (n) => '€' + int.format(Math.round(n));
  const day = (iso) => Math.floor(Date.parse(iso + 'T00:00:00Z') / DAY);
  const iso = (d) => new Date(d * DAY).toISOString().slice(0, 10);
  const dayMonth = (d) => { const t = new Date(d * DAY); return `${t.getUTCDate()} ${MONTHS[t.getUTCMonth()]}`; };
  const year = (d) => new Date(d * DAY).getUTCFullYear();
  const date = (d) => `${dayMonth(d)} ${year(d)}`;
  const range = (a, b) => {
    if (a === b) return date(a);
    const sameYear = year(a) === year(b);
    const start = !sameYear ? date(a) : iso(a).slice(0, 7) === iso(b).slice(0, 7) ? new Date(a * DAY).getUTCDate() : dayMonth(a);
    return `${start} to ${date(b)}`;
  };
  const norm = (s) => s.toLowerCase().normalize('NFD').replace(/\p{M}/gu, '').replace(/\s+/g, ' ').trim();
  const andList = (a) => (a.length < 2 ? a[0] : a.slice(0, -1).join(', ') + ' and ' + a.at(-1));
  const plural = (n, [one, many]) => `${int.format(n)} ${n === 1 ? one : many}`;
  const ballot = '<svg class="ballot" viewBox="0 0 22 22" aria-hidden="true"><circle cx="11" cy="11" r="8.5"/><path pathLength="100" d="M4.6 10.4C6.6 8 8.4 5.6 10.4 4.2 9 7.6 7 11 5.6 14.4 8.8 11 12 7.4 15.2 5 13 9 10.4 13 8.4 17 11.6 14 14.8 10.4 18 8.2 16.4 11.2 14.6 14 13.2 17.6"/></svg>';
  const now = new Date();
  const MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];
  const monday = (d) => d - ((d + 3) % 7); // day 0 was a Thursday
  const today = Math.floor(Date.UTC(now.getFullYear(), now.getMonth(), now.getDate()) / DAY);

  // --- state ---------------------------------------------------------------
  let rows = [];
  let updated = {};
  let advNames = new Map();
  const fresh = () => ({ who: new Set(), adv: new Set(), el: new Set(), ch: new Set(), from: null, to: null, q: '', skipFlags: false });
  let state = { src: 'pr', view: 'party', sort: 'total', desc: true, ...fresh() };
  let shown = PAGE;
  let allWho = false;

  function readUrl() {
    const p = new URLSearchParams(location.hash.slice(1));
    const pick = (key, allowed) => new Set((p.get(key) || '').split('~').filter((v) => v && (!allowed || Object.hasOwn(allowed, v))));
    const okDate = (v) => (/^20\d\d-\d\d-\d\d$/.test(v || '') && !Number.isNaN(day(v)) ? day(v) : null);
    const src = Object.hasOwn(SOURCES, p.get('source')) ? p.get('source') : 'pr';
    state = {
      ...state, src,
      who: pick('who', WHO), adv: new Set([...pick('advertiser')].filter((k) => advNames.has(k))),
      el: pick('election', ELECTIONS), ch: pick('channel', CHANNELS[src]),
      from: okDate(p.get('from')), to: okDate(p.get('to')), q: p.get('q') || '', skipFlags: p.get('typos') === 'out',
      view: p.get('group') === 'advertiser' ? 'adv' : 'party',
    };
    $('q').value = state.q;
  }
  function writeUrl() {
    const p = new URLSearchParams();
    if (state.src !== 'pr') p.set('source', state.src);
    for (const [key, set] of [['who', state.who], ['advertiser', state.adv], ['election', state.el], ['channel', state.ch]]) if (set.size) p.set(key, [...set].join('~'));
    if (state.from != null) p.set('from', iso(state.from));
    if (state.to != null) p.set('to', iso(state.to));
    if (state.q.trim()) p.set('q', state.q.trim());
    if (state.skipFlags) p.set('typos', 'out');
    if (state.view === 'adv') p.set('group', 'advertiser');
    const hash = p.toString();
    history.replaceState(null, '', hash ? '#' + hash : location.pathname + location.search);
  }

  // Rows that pass every filter except the ones named in `skip`. Leaving a
  // filter out of its own list is what keeps its other options countable.
  function select(skip = '') {
    const words = norm(state.q).split(' ').filter(Boolean);
    const anyone = skip === 'who' || (!state.who.size && !state.adv.size);
    return rows.filter((r) =>
      r.s === state.src &&
      (anyone || state.who.has(r.p) || state.adv.has(r.k)) &&
      (skip === 'el' || !state.el.size || state.el.has(r.e)) &&
      (skip === 'ch' || !state.ch.size || r.c.some((c) => state.ch.has(c))) &&
      (skip === 'time' || ((state.from == null || r.b >= state.from) && (state.to == null || r.a0 <= state.to))) &&
      (!(state.skipFlags && skip !== 'flags') || !r.f) &&
      words.every((w) => r.hay.includes(w)));
  }
  const sum = (list) => list.reduce((t, r) => t + r.t, 0);
  function group(list, key) {
    const m = new Map();
    for (const r of list) for (const k of [].concat(key(r))) { const g = m.get(k) || { n: 0, t: 0 }; g.n++; g.t += r.t; m.set(k, g); }
    return m;
  }

  // Money per channel. Ster states it, politiekereclame.nl does not: there the
  // campaign total is split evenly over its channels.
  function byChannel(list) {
    const m = new Map(Object.keys(CHANNELS[state.src]).map((k) => [k, { t: 0, paid: 0, n: 0 }]));
    for (const r of list) for (const c of r.c) {
      const g = m.get(c);
      g.n++;
      if (r.x) { g.t += r.x[c][0]; g.paid += r.x[c][1]; } else g.t += r.t / r.c.length;
    }
    return [...m].filter(([, g]) => g.n).sort((a, b) => b[1].t - a[1].t);
  }

  const active = () => state.who.size + state.adv.size + state.el.size + state.ch.size + (state.from != null || state.to != null) + (state.q.trim() ? 1 : 0) + (state.skipFlags ? 1 : 0);
  function update(change, { keepRows } = {}) {
    if (change) change();
    if (!keepRows) shown = PAGE;
    writeUrl();
    render();
  }
  const toggle = (set, key) => (set.has(key) ? set.delete(key) : set.add(key));
  const clearAll = () => update(() => { Object.assign(state, fresh()); $('q').value = ''; });

  // --- wording -------------------------------------------------------------
  function whoText() {
    const names = [...[...state.who].map((k) => WHO[k]), ...[...state.adv].map((k) => advNames.get(k))];
    if (!names.length) return 'all advertisers';
    return names.length > 3 ? `${names.slice(0, 2).join(', ')} and ${names.length - 2} others` : andList(names);
  }
  const elText = () => (state.el.size ? andList([...state.el].map((k) => ELECTIONS[k].phrase)) : 'every election and topic');
  const chText = () => (state.ch.size ? andList([...state.ch].map((k) => { const n = CHANNELS[state.src][k]; return /^(TV|Online)/.test(n) ? n.replace('Online', 'online') : n.toLowerCase(); })) : 'all channels');
  function timeText() {
    const { from, to } = state;
    if (from == null && to == null) return 'at any time';
    if (to == null) return `since ${date(from)}`;
    if (from == null) return `up to ${date(to)}`;
    return from === to ? `on ${date(from)}` : `between ${date(from)} and ${date(to)}`;
  }

  // --- render --------------------------------------------------------------
  let lastTotal = null;
  let ticking = 0;
  let landing = 0;
  function countTo(el, value) {
    cancelAnimationFrame(ticking);
    clearTimeout(landing);
    const from = lastTotal;
    lastTotal = value;
    if (from == null || from === value || document.hidden || matchMedia('(prefers-reduced-motion: reduce)').matches) { el.textContent = euro(value); return; }
    const t0 = performance.now();
    const step = (t) => {
      const p = Math.min(1, (t - t0) / 320);
      el.textContent = euro(from + (value - from) * (1 - (1 - p) ** 3));
      if (p < 1) ticking = requestAnimationFrame(step);
    };
    ticking = requestAnimationFrame(step);
    // Browsers pause animation frames in covered windows; the total must be right regardless.
    landing = setTimeout(() => { cancelAnimationFrame(ticking); el.textContent = euro(value); }, 400);
  }

  function render() {
    const list = select();
    const total = sum(list);
    renderSources();
    renderSentence(list, total);
    renderDock(list, total);
    renderTime();
    renderWho();
    renderChannels();
    renderTable(list);
    $('clear').hidden = !active();
    $('live').textContent = `${plural(list.length, SOURCES[state.src].unit)}, ${euro(total)}`;
  }

  function renderSources() {
    const box = $('sources');
    if (!box.children.length) {
      box.innerHTML = Object.entries(SOURCES).map(([k, s]) => {
        const all = rows.filter((r) => r.s === k);
        return `<label class="source"><input type="radio" name="source" value="${k}"><b>${s.name.replace('reclame', '<wbr>reclame')}</b><span>${k === 'dpg' ? '<span class="cnt">about </span>' : ''}${euro(sum(all))}<span class="cnt"> in ${plural(all.length, s.unit)}</span></span></label>`;
      }).join('');
      box.addEventListener('change', (e) => update(() => {
        state.src = e.target.value;
        state.ch = new Set([...state.ch].filter((c) => c in CHANNELS[state.src]));
        lastTotal = null;
      }));
    }
    box.querySelector(`[value="${state.src}"]`).checked = true;
  }

  function renderSentence(list, total) {
    const el = $('sentence');
    const { src } = state;
    if (!el.dataset.ready) {
      el.innerHTML = '<span id="s-about"></span><strong id="s-total"></strong> <span id="s-verb"></span> <strong id="s-n"></strong> by ' +
        ['who', 'el', 'ch', 'time'].map((k) => `<button type="button" class="token" data-pop="${k}" aria-haspopup="dialog"></button>`).join('|')
          .replace('|', ' for ').replace('|', ' on ').replace('|', ', running ') + '.';
      el.dataset.ready = '1';
      el.hidden = false;
      $('loading').hidden = true;
    }
    $('s-about').textContent = src === 'dpg' ? 'About ' : '';
    $('s-verb').textContent = src === 'dpg' ? 'spent on' : 'declared for';
    $('s-n').textContent = plural(list.length, SOURCES[src].unit);
    countTo($('s-total'), total);
    const words = { who: whoText(), el: elText(), ch: chText(), time: timeText() };
    const on = { who: state.who.size + state.adv.size, el: state.el.size, ch: state.ch.size, time: state.from != null || state.to != null };
    for (const b of el.querySelectorAll('.token')) { b.textContent = words[b.dataset.pop]; b.classList.toggle('on', !!on[b.dataset.pop]); }

    const part = list.reduce((t, r) => t + (r.m || 0), 0);
    const parts = [];
    if (src === 'pr' && list.length) parts.push(`${euro(part)} of it bought media space; the rest went to things like design and production.`);
    if (src === 'ster' && list.length) parts.push(`${euro(part)} of it was paid to Ster itself.`);
    if (src === 'dpg') parts.push('DPG only publishes price brackets, so amounts are estimates.');
    if (state.ch.size && src !== 'dpg') parts.push('Totals count each campaign in full, including its other channels.');
    if (updated[src]) parts.push(`Checked for new declarations on ${date(day(updated[src].slice(0, 10)))}.`);
    $('subline').textContent = parts.join(' ');

    const flagged = select('flags').filter((r) => r.f);
    $('flagline').hidden = !flagged.length;
    if (flagged.length) {
      const them = flagged.length === 1 ? ['1 declaration that looks like a typo', 'it'] : [`${flagged.length} declarations that look like typos`, 'them'];
      $('flagline').innerHTML = `${state.skipFlags ? 'Leaves out' : 'Includes'} ${them[0]}, worth ${euro(sum(flagged))}. <button type="button" class="link" id="flag-toggle">${state.skipFlags ? 'Count' : 'Leave'} ${them[1]}${state.skipFlags ? '' : ' out'}</button>`;
      $('flag-toggle').onclick = () => { update(() => { state.skipFlags = !state.skipFlags; }); $('flag-toggle')?.focus(); };
    }
  }

  function renderDock(list, total) {
    $('dock-total').textContent = euro(total);
    const chip = (kind, key, label) => `<button type="button" class="chip" data-kind="${kind}" data-key="${esc(key)}" aria-label="Remove filter ${esc(label)}">${esc(label)}</button>`;
    $('chips').innerHTML = [
      ...[...state.who].map((k) => chip('who', k, WHO[k])),
      ...[...state.adv].map((k) => chip('adv', k, advNames.get(k))),
      ...[...state.el].map((k) => chip('el', k, ELECTIONS[k].name)),
      ...[...state.ch].map((k) => chip('ch', k, CHANNELS[state.src][k])),
      state.from != null || state.to != null ? chip('time', '', timeText().replace(/^./, (c) => c.toUpperCase())) : '',
      state.q.trim() ? chip('q', '', `“${state.q.trim()}”`) : '',
      state.skipFlags ? chip('flags', '', 'Without likely typos') : '',
    ].join('');
    syncDock();
  }
  let pastFilters = false;
  function syncDock() {
    const show = pastFilters && active() > 0;
    $('dock').classList.toggle('show', show);
    $('dock').inert = !show;
    $('dock').setAttribute('aria-hidden', String(!show));
  }

  function barRow({ key, name, value, max, on, dim, bars, title }) {
    const w = (v) => `${max ? Math.max(0, (v / max) * 100) : 0}%`;
    return `<button type="button" class="row${on ? ' on' : ''}${dim ? ' dim' : ''}" data-key="${esc(key)}" aria-pressed="${on}" title="${esc(title)}">${ballot}<span class="nm">${esc(name)}</span><span class="track">${bars.map(([v, c]) => `<i class="${c}" style="width:${w(v)}"></i>`).join('')}</span><span class="val">${euro(value)}</span></button>`;
  }
  // Redraw the rows but keep keyboard focus, and let bars grow from where they were.
  function paint(box, html) {
    const focus = box.contains(document.activeElement) ? document.activeElement.dataset.key : null;
    const before = new Map([...box.querySelectorAll('.row')].map((r) => [r.dataset.key, { on: r.classList.contains('on'), w: [...r.querySelectorAll('.track i')].map((i) => i.style.width) }]));
    box.innerHTML = html;
    const items = [...box.querySelectorAll('.row')];
    const goals = items.map((r) => [...r.querySelectorAll('.track i')].map((i) => i.style.width));
    items.forEach((r) => {
      const old = before.get(r.dataset.key);
      if (!old) return;
      r.querySelectorAll('.track i').forEach((i, n) => { if (old.w[n]) i.style.width = old.w[n]; });
      if (r.classList.contains('on') && !old.on) { r.classList.remove('on'); r.dataset.tick = '1'; }
    });
    void box.offsetWidth;
    items.forEach((r, n) => {
      r.querySelectorAll('.track i').forEach((i, m) => { i.style.width = goals[n][m]; });
      if (r.dataset.tick) r.classList.add('on');
    });
    if (focus != null) items.find((r) => r.dataset.key === focus)?.focus({ preventScroll: true });
  }

  function renderWho() {
    const byParty = state.view === 'party';
    const list = select('who');
    const groups = [...group(list, (r) => (byParty ? r.p : r.k))].sort((a, b) => b[1].t - a[1].t);
    const chosen = byParty ? state.who : state.adv;
    const any = state.who.size + state.adv.size > 0;
    const top = allWho ? groups.slice(0, 200) : groups.filter(([k], i) => i < 12 || chosen.has(k));
    const max = groups[0]?.[1].t || 0;
    paint($('who'), top.map(([k, g]) => barRow({
      key: k, name: byParty ? WHO[k] : advNames.get(k), value: g.t, max, on: chosen.has(k), dim: any && !chosen.has(k), bars: [[g.t, '']],
      title: `${byParty ? WHO[k] : advNames.get(k)}: ${euro(g.t)} in ${plural(g.n, SOURCES[state.src].unit)}`,
    })).join('') || '<p class="note">Nobody matches these filters.</p>');
    $('who-more').hidden = groups.length <= 12;
    $('who-more').textContent = allWho ? 'Show the 12 largest' : `Show ${groups.length > 200 ? 'the 200 largest' : `all ${groups.length}`}`;
    for (const b of document.querySelectorAll('.switch button')) b.setAttribute('aria-pressed', String(b.dataset.view === state.view));
  }

  function renderChannels() {
    const list = select('ch');
    const data = byChannel(list);
    const max = data[0]?.[1].t || 0;
    const ster = state.src === 'ster';
    $('ch-key').hidden = !ster;
    paint($('channels'), data.map(([k, g]) => barRow({
      key: k, name: CHANNELS[state.src][k], value: g.t, max, on: state.ch.has(k), dim: state.ch.size > 0 && !state.ch.has(k),
      bars: ster ? [[g.paid, 'first'], [g.t - g.paid, 'rest']] : [[g.t, '']],
      title: `${CHANNELS[state.src][k]}: ${euro(g.t)}${ster ? `, of which ${euro(g.paid)} paid to Ster` : ''}, ${plural(g.n, SOURCES[state.src].unit)}`,
    })).join('') || '<p class="note">No channels match these filters.</p>');
    const none = list.filter((r) => !r.c.length);
    $('ch-note').textContent = state.src === 'pr'
      ? `Estimates. The platform doesn’t give amounts per channel, so we split each campaign evenly over the channels it lists.${none.length ? ` ${plural(none.length, ['campaign lists', 'campaigns list'])} no channel (${euro(sum(none))}) and ${none.length === 1 ? 'is' : 'are'} left out here.` : ''}`
      : ster ? 'Exact amounts from the statements. They are provisional until a campaign ends.' : 'Estimates, based on DPG’s price brackets.';
  }

  // --- timeline ------------------------------------------------------------
  const T = { h: 170, top: 24, base: 142 };
  let span = [0, 0];
  let weeks = [];
  let X = (d) => d;
  function renderTime() {
    const box = $('time');
    const all = rows.filter((r) => r.s === state.src);
    const lo = monday(Math.max(day('2025-06-02'), Math.min(...all.map((r) => r.a0))));
    const hi = monday(Math.min(day('2027-04-05'), Math.max(...all.map((r) => r.b)))) + 7;
    span = [lo, hi];
    weeks = Array.from({ length: (hi - lo) / 7 }, (_, i) => ({ d: lo + i * 7, n: 0 }));
    for (const r of select('time')) {
      for (let i = Math.max(0, Math.floor((r.a0 - lo) / 7)); i < weeks.length && weeks[i].d <= r.b; i++) if (weeks[i].d + 6 >= r.a0) weeks[i].n++;
    }
    const W = box.clientWidth;
    const max = Math.max(1, ...weeks.map((w) => w.n));
    X = (d) => ((d - lo) / (hi - lo)) * W;
    const Y = (n) => (n / max) * (T.base - T.top);
    const bw = Math.max(1, W / weeks.length - (W > 600 ? 2 : 1));
    const f = state.from ?? -Infinity;
    const t = state.to ?? Infinity;
    const picked = state.from != null || state.to != null;
    let s = '';
    const x0 = X(Math.max(lo, Math.min(hi, f)));
    const x1 = X(Math.max(lo, Math.min(hi, t + 1)));
    if (picked) s += `<rect class="sel" x="${x0}" y="${T.top}" width="${Math.max(0, x1 - x0)}" height="${T.base - T.top}"/>`;
    for (const w of weeks) if (w.n) s += `<rect class="wk${w.d + 6 >= f && w.d <= t ? '' : ' out'}" x="${X(w.d).toFixed(1)}" y="${(T.base - Math.max(1.5, Y(w.n))).toFixed(1)}" width="${bw.toFixed(1)}" height="${Math.max(1.5, Y(w.n)).toFixed(1)}" rx="1"/>`;
    s += `<line class="axis" x1="0" x2="${W}" y1="${T.base}" y2="${T.base}"/>`;
    const gap = W < 500 ? 3 : W < 900 ? 2 : 1;
    const first = new Date(lo * DAY);
    for (let m = 1; m < 40; m++) {
      const at = new Date(Date.UTC(first.getUTCFullYear(), first.getUTCMonth() + m, 1));
      const d = at / DAY;
      if (d > hi - 14) break;
      if (at.getUTCMonth() % gap) continue;
      const label = at.getUTCMonth() ? MONTHS[at.getUTCMonth()] : at.getUTCFullYear(); // the year stands in for January
      s += `<line class="axis" x1="${X(d)}" x2="${X(d)}" y1="${T.base}" y2="${T.base + 5}"/><text x="${X(d)}" y="${T.base + 20}"${at.getUTCMonth() ? '' : ' class="vote-t"'}>${label}</text>`;
    }
    for (const [v, name] of VOTES) {
      const d = day(v);
      if (d < lo || d > hi) continue;
      const x = X(d);
      const left = x > W - 90;
      s += `<line class="vote" x1="${x}" x2="${x}" y1="10" y2="${T.base}"/><text class="vote-t" x="${x + (left ? -6 : 6)}" y="15" text-anchor="${left ? 'end' : 'start'}">${W < 600 ? name.replace('Parliament', 'National') : `${name} vote`}</text>`;
    }
    if (picked) s += [state.from != null ? x0 : null, state.to != null ? x1 : null].filter((x) => x != null).map((x) => `<line class="edge" x1="${x}" x2="${x}" y1="${T.top}" y2="${T.base}"/>`).join('');

    if (!box.dataset.ready) {
      box.innerHTML = '<svg role="img"></svg><div class="grip" data-edge="from" role="slider" tabindex="0" aria-label="Start of the period"></div><div class="grip" data-edge="to" role="slider" tabindex="0" aria-label="End of the period"></div><div class="tip" hidden></div>';
      box.dataset.ready = '1';
      bindTime(box);
    }
    const svg = box.querySelector('svg');
    svg.innerHTML = s;
    const peak = weeks.reduce((a, b) => (b.n > a.n ? b : a), weeks[0]);
    svg.setAttribute('aria-label', `${SOURCES[state.src].unit[1]} running per week. The busiest week starts on ${date(peak.d)}, with ${int.format(peak.n)}.`);
    for (const g of box.querySelectorAll('.grip')) {
      g.classList.toggle('on', state[g.dataset.edge] != null);
      const edge = g.dataset.edge;
      const v = edge === 'from' ? Math.max(lo, state.from ?? lo) : Math.min(hi - 1, state.to ?? hi - 1);
      g.style.left = `${X(edge === 'from' ? v : v + 1)}px`;
      g.setAttribute('aria-valuemin', lo); g.setAttribute('aria-valuemax', hi - 1); g.setAttribute('aria-valuenow', v); g.setAttribute('aria-valuetext', date(v));
    }
    const unit = SOURCES[state.src].unit[1];
    $('h-time').textContent = `${unit[0].toUpperCase()}${unit.slice(1)} running per week`;
  }

  function setRange(a, b) {
    const [lo, hi] = span;
    if (a > b) [a, b] = [b, a];
    state.from = a <= lo ? null : a;
    state.to = b >= hi - 1 ? null : b;
  }
  function bindTime(box) {
    const tip = box.querySelector('.tip');
    const at = (e) => {
      const r = box.getBoundingClientRect();
      const [lo, hi] = span;
      return Math.max(lo, Math.min(hi - 1, Math.floor(lo + ((e.clientX - r.left) / r.width) * (hi - lo))));
    };
    let drag = null;
    let frame = 0;
    const redraw = () => { cancelAnimationFrame(frame); frame = requestAnimationFrame(() => update()); };
    box.addEventListener('pointerdown', (e) => {
      if (e.button) return;
      const edge = e.target.dataset?.edge;
      const [lo, hi] = span;
      drag = { x: e.clientX, edge, start: at(e), moved: false, from: state.from ?? lo, to: state.to ?? hi - 1 };
      box.setPointerCapture(e.pointerId);
      if (!edge) e.preventDefault();
    });
    box.addEventListener('pointermove', (e) => {
      const d = at(e);
      if (drag) {
        if (!drag.moved && Math.abs(e.clientX - drag.x) < 4) return;
        drag.moved = true;
        tip.hidden = true;
        if (drag.edge === 'from') setRange(Math.min(monday(d), drag.to), drag.to);
        else if (drag.edge === 'to') setRange(drag.from, Math.max(monday(d) + 6, drag.from));
        else setRange(monday(Math.min(drag.start, d)), monday(Math.max(drag.start, d)) + 6);
        redraw();
        return;
      }
      if (e.pointerType === 'touch') return;
      const w = weeks[Math.floor((d - span[0]) / 7)];
      if (!w) return;
      tip.hidden = false;
      tip.textContent = `Week of ${date(w.d)}: ${plural(w.n, SOURCES[state.src].unit)}`;
      const half = tip.offsetWidth / 2;
      tip.style.left = `${Math.max(half, Math.min(box.clientWidth - half, X(w.d + 3.5)))}px`;
    });
    const stop = () => { drag = null; };
    box.addEventListener('pointerup', (e) => {
      // A plain click picks that one week
      if (drag && !drag.moved && !drag.edge) {
        const w = weeks[Math.floor((at(e) - span[0]) / 7)];
        if (w) update(() => { state.from = w.d; state.to = w.d + 6; });
      }
      stop();
    });
    box.addEventListener('pointercancel', stop);
    box.addEventListener('pointerleave', () => { tip.hidden = true; });
    box.addEventListener('keydown', (e) => {
      const edge = e.target.dataset?.edge;
      const step = { ArrowLeft: -7, ArrowDown: -7, ArrowRight: 7, ArrowUp: 7, PageDown: -28, PageUp: 28 }[e.key];
      if (!edge || (!step && e.key !== 'Home' && e.key !== 'End')) return;
      e.preventDefault();
      const [lo, hi] = span;
      let a = state.from ?? lo;
      let b = state.to ?? hi - 1;
      const move = (v) => (e.key === 'Home' ? lo : e.key === 'End' ? hi - 1 : v + step);
      if (edge === 'from') a = Math.min(b, Math.max(lo, move(a))); else b = Math.max(a, Math.min(hi - 1, move(b)));
      update(() => setRange(a, b));
    });
  }

  // --- table ---------------------------------------------------------------
  const BRACKET = (t) => (t < 1000 ? 'Under €1,000' : t < 10001 ? '€1,001 to €10,000' : 'Over €10,000');
  const COLS = {
    who: { label: 'Advertiser', get: (r) => norm(r.a), first: false },
    election: { label: 'Election or topic', get: (r) => Object.keys(ELECTIONS).indexOf(r.e), first: false },
    start: { label: 'Period', get: (r) => r.a0, first: true },
    channels: { label: 'Channels' },
    total: { label: 'Total', get: (r) => r.t, first: true, num: true },
  };
  function sorted(list) {
    const { get } = COLS[state.sort];
    const dir = state.desc ? -1 : 1;
    return [...list].sort((a, b) => { const x = get(a); const y = get(b); return (x < y ? -1 : x > y ? 1 : 0) * dir || b.t - a.t; });
  }
  function renderTable(list) {
    const unit = SOURCES[state.src].unit;
    $('h-list').textContent = list.length === 1 ? `The ${unit[0]}` : `All ${plural(list.length, unit)}`;
    const thead = document.querySelector('#table thead');
    const focus = thead.contains(document.activeElement) ? document.activeElement.dataset.sort : null;
    thead.innerHTML = '<tr>' + Object.entries(COLS).map(([k, c]) =>
      `<th scope="col"${c.num ? ' class="num"' : ''}${state.sort === k ? ` aria-sort="${state.desc ? 'descending' : 'ascending'}"` : ''}>${c.get ? `<button type="button" data-sort="${k}">${c.label}</button>` : `<span>${c.label}</span>`}</th>`).join('') + '</tr>';
    if (focus) thead.querySelector(`[data-sort="${focus}"]`)?.focus({ preventScroll: true });
    const names = CHANNELS[state.src];
    document.querySelector('#table tbody').innerHTML = sorted(list).slice(0, shown).map((r) => `<tr>
      <td><span class="a-name">${esc(r.a)}</span>${r.n ? `<span class="sub">${r.u ? `<a href="${esc(r.u)}" target="_blank" rel="noopener">${esc(r.n)}</a>` : esc(r.n)}</span>` : ''}${r.f ? `<span class="warn">${esc(r.f)}</span>` : ''}</td>
      <td class="when">${ELECTIONS[r.e].name}</td><td class="when">${range(r.a0, r.b)}</td><td>${r.c.map((c) => names[c]).join(', ') || 'Not stated'}</td>
      <td class="num">${r.s === 'dpg' ? BRACKET(r.t) : euro(r.t)}</td></tr>`).join('');
    document.querySelector('.table-wrap').hidden = !list.length;
    $('empty').hidden = !!list.length;
    const left = list.length - shown;
    $('more').hidden = left <= 0;
    $('more').textContent = `Show ${Math.min(left, 100)} more`;
    $('csv').hidden = !list.length;
  }

  function downloadCsv() {
    const list = sorted(select());
    const head = ['source', 'advertiser', 'group', 'campaign', 'election', 'start', 'end', 'channels', state.src === 'dpg' ? 'estimated_eur' : 'total_eur', state.src === 'ster' ? 'paid_to_ster_eur' : 'media_spend_eur', 'url', 'note'];
    // A leading =, +, - or @ would run as a formula in a spreadsheet
    const cell = (v) => { let s = String(v ?? ''); if (typeof v === 'string' && /^[=+\-@\t]/.test(s)) s = "'" + s; return /[",\n\r]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s; };
    const body = list.map((r) => [SOURCES[r.s].name, r.a, WHO[r.p], r.n, ELECTIONS[r.e].long, r.d0, r.d1, r.c.map((c) => CHANNELS[r.s][c]).join('; '), r.t, r.m, r.u, r.f].map(cell).join(','));
    const link = document.createElement('a');
    link.href = URL.createObjectURL(new Blob(['\ufeff' + [head.join(','), ...body].join('\r\n')], { type: 'text/csv;charset=utf-8' }));
    link.download = `political-ads-${state.src}-${iso(today)}.csv`;
    link.click();
    setTimeout(() => URL.revokeObjectURL(link.href), 1000);
  }

  // --- pickers -------------------------------------------------------------
  const pop = $('pop');
  let opener = null;
  const TITLES = { who: 'Advertisers', el: 'Elections and topics', ch: 'Channels', time: 'Period' };

  function option(kind, key, name, g, on) {
    return `<label class="opt${g || on ? '' : ' none'}"><input type="checkbox" data-kind="${kind}" value="${esc(key)}"${on ? ' checked' : ''}>${ballot}<span>${esc(name)}</span><em>${g ? euro(g.t) : 'none'}</em></label>`;
  }
  function options(kind, find = '') {
    if (kind === 'el') { const g = group(select('el'), (r) => r.e); return Object.entries(ELECTIONS).map(([k, e]) => option('el', k, e.long, g.get(k), state.el.has(k))).join(''); }
    if (kind === 'ch') { const g = new Map(byChannel(select('ch'))); return Object.entries(CHANNELS[state.src]).filter(([k]) => rows.some((r) => r.s === state.src && r.c.includes(k))).map(([k, n]) => option('ch', k, n, g.get(k), state.ch.has(k))).join(''); }
    const list = select('who');
    const parties = group(list, (r) => r.p);
    const words = norm(find).split(' ').filter(Boolean);
    const hit = (s) => words.every((w) => norm(s).includes(w));
    const block = (title, map) => {
      const items = Object.entries(map).filter(([k, n]) => hit(n + ' ' + k)).sort((a, b) => (parties.get(b[0])?.t || 0) - (parties.get(a[0])?.t || 0));
      return items.length ? `<h3>${title}</h3>` + items.map(([k, n]) => option('who', k, n, parties.get(k), state.who.has(k))).join('') : '';
    };
    let html = block('National parties, with local branches', PARTIES) + block('Everyone else', OTHERS);
    const advs = group(list, (r) => r.k);
    const found = words.length ? [...advNames].filter(([k, n]) => (advs.has(k) || state.adv.has(k)) && hit(n)).sort((a, b) => (advs.get(b[0])?.t || 0) - (advs.get(a[0])?.t || 0)) : [...advNames].filter(([k]) => state.adv.has(k));
    if (found.length) html += '<h3>Single advertisers</h3>' + found.slice(0, 40).map(([k, n]) => option('adv', k, n, advs.get(k), state.adv.has(k))).join('');
    if (found.length > 40) html += `<h3>${found.length - 40} more. Type more to narrow it down.</h3>`;
    return html || '<h3>No advertiser has that name in this view.</h3>';
  }
  const resolve = (v) => (typeof v === 'number' ? today + v : v ? day(v) : null);

  function openPop(kind, from) {
    opener = from;
    pop.dataset.kind = kind;
    pop.setAttribute('aria-label', TITLES[kind]);
    let body;
    if (kind === 'time') {
      const presets = PRESETS.map(([n, a, b], i) => { const on = resolve(a) === state.from && resolve(b) === state.to; return `<button type="button" class="preset" data-preset="${i}" aria-pressed="${on}">${n}</button>`; }).join('');
      body = `<div class="presets"><button type="button" class="preset" data-preset="any" aria-pressed="${state.from == null && state.to == null}">Any time</button>${presets}</div>
        <div class="dates"><label>From<input type="date" data-date="from" value="${state.from != null ? iso(state.from) : ''}"></label><label>Up to<input type="date" data-date="to" value="${state.to != null ? iso(state.to) : ''}"></label></div>`;
    } else {
      body = `${kind === 'who' ? '<div class="find"><input type="search" id="find" placeholder="Find a party, town or organisation" aria-label="Find a party, town or organisation" autocomplete="off"></div>' : ''}<div class="opts">${options(kind)}</div>`;
    }
    pop.innerHTML = `<div class="pop-head"><h2>${TITLES[kind]}</h2><button type="button" class="quiet" data-act="reset">Clear</button></div>${body}<div class="pop-foot"><span id="pop-n"></span><button type="button" class="solid" data-act="done">Done</button></div>`;
    popCount();
    pop.showPopover();
    place();
    (pop.querySelector(matchMedia('(pointer: fine)').matches ? '#find, .opt input, .preset' : '.solid'))?.focus();
  }
  function popCount() { $('pop-n').textContent = plural(select().length, SOURCES[state.src].unit); pop.querySelector('[data-act="reset"]').hidden = !{ who: state.who.size + state.adv.size, el: state.el.size, ch: state.ch.size, time: +(state.from != null || state.to != null) }[pop.dataset.kind]; }
  // Placed once, on opening: the sentence re-wraps while you tick options, and
  // the picker should stay put under the pointer.
  function place() {
    if (!opener || !pop.matches(':popover-open')) return;
    const r = opener.getClientRects()[0];
    if (!r) return;
    const below = innerHeight - r.bottom - 20;
    const above = r.top - 20;
    const up = below < 320 && above > below;
    pop.style.maxHeight = `${Math.max(220, Math.min(540, up ? above : below))}px`;
    pop.style.left = `${Math.max(12, Math.min(innerWidth - pop.offsetWidth - 12, r.left))}px`;
    pop.style.top = up ? 'auto' : `${r.bottom + 8}px`;
    pop.style.bottom = up ? `${innerHeight - r.top + 8}px` : 'auto';
  }
  function refreshPop() {
    const box = pop.querySelector('.opts');
    if (box) {
      // Update amounts in place so the tick animation and the scroll position survive
      const next = document.createElement('div');
      next.innerHTML = options(pop.dataset.kind, $('find')?.value);
      const amounts = new Map([...next.querySelectorAll('.opt')].map((o) => { const i = o.querySelector('input'); return [i.dataset.kind + i.value, o.querySelector('em').textContent]; }));
      for (const o of box.querySelectorAll('.opt')) { const i = o.querySelector('input'); const v = amounts.get(i.dataset.kind + i.value); if (v) o.querySelector('em').textContent = v; }
    }
    popCount();
  }
  pop.addEventListener('change', (e) => {
    const { kind, date: edge } = e.target.dataset;
    if (kind) { update(() => toggle(state[kind], e.target.value)); refreshPop(); }
    if (edge) {
      const v = /^20\d\d-/.test(e.target.value) ? day(e.target.value) : null;
      update(() => { state[edge] = v; if (state.from != null && state.to != null && state.from > state.to) state[edge === 'from' ? 'to' : 'from'] = v; });
      for (const k of ['from', 'to']) pop.querySelector(`[data-date="${k}"]`).value = state[k] != null ? iso(state[k]) : '';
      pop.querySelectorAll('.preset').forEach((b) => b.setAttribute('aria-pressed', 'false'));
      popCount();
    }
  });
  pop.addEventListener('input', (e) => { if (e.target.id === 'find') { pop.querySelector('.opts').innerHTML = options('who', e.target.value); pop.querySelector('.opts').scrollTop = 0; } });
  pop.addEventListener('click', (e) => {
    const b = e.target.closest('button');
    if (!b) return;
    if (b.dataset.act === 'done') pop.hidePopover();
    if (b.dataset.act === 'reset') {
      const kind = pop.dataset.kind;
      update(() => { if (kind === 'time') state.from = state.to = null; else { state[kind].clear(); if (kind === 'who') state.adv.clear(); } });
      const from = opener;
      pop.hidePopover();
      openPop(kind, from);
    }
    if (b.dataset.preset) {
      const p = PRESETS[b.dataset.preset];
      update(() => { state.from = p ? resolve(p[1]) : null; state.to = p ? resolve(p[2]) : null; });
      pop.hidePopover();
    }
  });
  pop.addEventListener('toggle', (e) => { if (e.newState === 'closed' && (document.activeElement === document.body || pop.contains(document.activeElement))) opener?.focus({ preventScroll: true }); });

  // --- wiring --------------------------------------------------------------
  function bind() {
    $('sentence').addEventListener('click', (e) => { const b = e.target.closest('.token'); if (b) openPop(b.dataset.pop, b); });
    let wait = 0;
    $('q').addEventListener('input', (e) => { clearTimeout(wait); wait = setTimeout(() => update(() => { state.q = e.target.value; }), 140); });
    $('clear').onclick = () => { clearAll(); $('q').focus({ preventScroll: true }); };
    $('dock-clear').onclick = clearAll;
    $('empty-clear').onclick = clearAll;
    $('who').addEventListener('click', (e) => { const r = e.target.closest('.row'); if (r) update(() => toggle(state.view === 'party' ? state.who : state.adv, r.dataset.key)); });
    $('channels').addEventListener('click', (e) => { const r = e.target.closest('.row'); if (r) update(() => toggle(state.ch, r.dataset.key)); });
    $('who-more').onclick = () => { allWho = !allWho; renderWho(); };
    document.querySelector('.switch').addEventListener('click', (e) => { const v = e.target.dataset.view; if (v) update(() => { state.view = v; allWho = false; }, { keepRows: true }); });
    document.querySelector('#table thead').addEventListener('click', (e) => {
      const k = e.target.dataset.sort;
      if (k) update(() => { state.desc = state.sort === k ? !state.desc : COLS[k].first; state.sort = k; });
    });
    $('more').onclick = () => { shown += 100; renderTable(select()); };
    $('csv').onclick = downloadCsv;
    $('chips').addEventListener('click', (e) => {
      const c = e.target.closest('.chip');
      if (!c) return;
      const { kind, key } = c.dataset;
      update(() => {
        if (kind === 'time') state.from = state.to = null;
        else if (kind === 'q') { state.q = ''; $('q').value = ''; } else if (kind === 'flags') state.skipFlags = false;
        else state[kind].delete(key);
      });
    });
    $('copy').onclick = async () => {
      const b = $('copy');
      try { await navigator.clipboard.writeText(location.href); b.textContent = 'Link copied'; } catch { b.textContent = 'Copy the address bar instead'; }
      setTimeout(() => { b.textContent = 'Copy link to this view'; }, 2200);
    };
    addEventListener('hashchange', () => {
      if (!/=/.test(location.hash) && location.hash) return; // a jump to a section
      readUrl(); render();
    });
    let width = $('time').clientWidth;
    new ResizeObserver(() => { const w = $('time').clientWidth; if (w && w !== width) { width = w; renderTime(); } }).observe($('time'));
    addEventListener('resize', place);
    new IntersectionObserver(([e]) => { pastFilters = !e.isIntersecting && e.boundingClientRect.top < 0; syncDock(); }).observe($('filters'));
  }

  fetch('data/ads.json', { cache: 'no-cache' })
    .then((r) => { if (!r.ok) throw new Error(r.status); return r.json(); })
    .then((data) => {
      updated = data.updated;
      rows = data.rows;
      for (const r of rows) {
        r.k = norm(r.a);
        r.a0 = day(r.d0);
        r.b = r.d1 ? day(r.d1) : r.a0;
        r.hay = norm(`${r.a} ${r.n || ''} ${WHO[r.p]}`);
        if (!advNames.has(r.k)) advNames.set(r.k, r.a);
      }
      readUrl();
      bind();
      render();
    })
    .catch(() => { $('loading').textContent = 'The declarations could not be loaded. Reload the page to try again.'; });
})();
