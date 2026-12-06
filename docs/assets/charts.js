//interactive charts for docs/index.html. plain SVG, no libraries. data: docs/data/ (site_data.R)
(() => {
'use strict';

//#### shared ####

const COL = {
  two: '#ff7f0e', three: '#1f77b4', ink: '#1f1f1f', ink2: '#4a4a4a', muted: '#6e6e6e',
  hair: '#e4e4e0', grid: '#ececea', band: '#e8e8e3', noCall: '#ecece8', nyk: '#1d428a', sas: '#1f1f1f'
};
//edge bins for the recommendation map, one-hue ramps around the 2/3 colors (same as article_analysis.R)
const RAMP = { 2: ['#ff8527', '#d96a04', '#af5401', '#873f00'], 3: ['#61b2f3', '#4294d3', '#1f77b4', '#045b90'] };
const BINS = ['1–2%', '2–3%', '3–5%', '5%+'];
const binOf = e => e < 0.02 ? 0 : e < 0.03 ? 1 : e < 0.05 ? 2 : 3;
const shotCol = k => k === '2' || k === 'two' ? COL.two : COL.three;

const NS = 'http://www.w3.org/2000/svg';
const $ = (s, r = document) => r.querySelector(s);
const $$ = (s, r = document) => [...r.querySelectorAll(s)];
function svg(tag, attrs = {}, parent) {
  const e = document.createElementNS(NS, tag);
  for (const k in attrs) e.setAttribute(k, attrs[k]);
  if (parent) parent.appendChild(e);
  return e;
}
function label(parent, x, y, str, attrs = {}) {
  const t = svg('text', { x, y, ...attrs }, parent);
  t.textContent = str;
  return t;
}
function html(tag, props = {}, ...kids) {
  const e = document.createElement(tag);
  Object.assign(e, props);
  e.append(...kids);
  return e;
}
const pct = (x, d = 1) => (100 * x).toFixed(d) + '%';
const pts = (x, d = 1) => (x < 0 ? '−' : '') + Math.abs(100 * x).toFixed(d);
const clock = s => { s = Math.round(s); return `${Math.floor(s / 60)}:${String(s % 60).padStart(2, '0')}`; };
const marginLab = m => m < 0 ? `Down ${-m}` : m === 0 ? 'Tied' : `Up ${m}`;
const fmt = n => n.toLocaleString('en-US');
const clamp = (v, a, b) => Math.max(a, Math.min(b, v));
function tint(hex, amt) {
  const n = parseInt(hex.slice(1), 16);
  return '#' + [n >> 16, (n >> 8) & 255, n & 255]
    .map(v => Math.round(v + (255 - v) * amt).toString(16).padStart(2, '0')).join('');
}
//white text where it clears 4.5:1, ink otherwise
function onFill(hex) {
  const n = parseInt(hex.slice(1), 16);
  const lum = [n >> 16, (n >> 8) & 255, n & 255].map(v => v / 255)
    .map(c => c <= 0.03928 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4)
    .reduce((a, c, i) => a + c * [0.2126, 0.7152, 0.0722][i], 0);
  return 1.05 / (lum + 0.05) >= 4.5 ? '#fff' : COL.ink;
}

//one tooltip for the page. lines: [{ text, cls: 'strong' | 'dim', key: color }]
const tip = (() => {
  const box = html('div', { className: 'tip' });
  box.setAttribute('aria-hidden', 'true');
  document.body.append(box);
  function show(x, y, lines) {
    box.replaceChildren(...lines.map(l => {
      const d = html('div', { className: l.cls || '' });
      if (l.key) {
        const k = html('span', { className: 'key' });
        k.style.background = l.key;
        d.append(k);
      }
      d.append(l.text);
      return d;
    }));
    box.style.display = 'block';
    const w = box.offsetWidth, h = box.offsetHeight;
    let left = x + 14, top = y - h - 10;
    if (left + w > innerWidth - 8) left = x - w - 14;
    if (left < 8) left = 8;
    if (top < 8) top = y + 18;
    box.style.left = left + 'px';
    box.style.top = top + 'px';
  }
  const hide = () => { box.style.display = 'none'; };
  addEventListener('scroll', hide, { passive: true });
  return { show, hide };
})();
//tooltip at a point in an svg's own coordinates (keyboard and button use)
function tipAt(svgEl, x, y, lines) {
  const r = svgEl.getBoundingClientRect();
  tip.show(r.left + x, r.top + y, lines);
}

//redraw a chart whenever its container changes width
function responsive(node, draw) {
  let w = 0;
  new ResizeObserver(() => {
    const nw = Math.round(node.clientWidth);
    if (nw && nw !== w) { w = nw; draw(w); }
  }).observe(node);
  return () => { if (w) draw(w); };
}
function newSvg(node, W, H, aria) {
  node.replaceChildren();
  return svg('svg', { viewBox: `0 0 ${W} ${H}`, width: W, height: H, role: 'img', 'aria-label': aria }, node);
}
function pointerXY(svgEl, e) {
  const r = svgEl.getBoundingClientRect();
  return [e.clientX - r.left, e.clientY - r.top];
}
function press(group, btn) {
  $$('button', group).forEach(b => b.setAttribute('aria-pressed', String(b === btn)));
}
//rounded data end on the side away from the baseline
function barPath(x0, x1, y, h, r = 4) {
  const dir = x1 >= x0 ? 1 : -1, w = Math.abs(x1 - x0);
  r = Math.min(r, w, h / 2);
  const xe = x1 - dir * r;
  return `M${x0},${y}H${xe}Q${x1},${y} ${x1},${y + r}V${y + h - r}Q${x1},${y + h} ${xe},${y + h}H${x0}Z`;
}

//the embedded games resize themselves
addEventListener('message', e => {
  const d = e.data;
  if (!d || typeof d.type !== 'string' || !(d.height > 0)) return;
  const frame = $$('iframe').find(f => f.contentWindow === e.source);
  if (frame && /:height$/.test(d.type)) frame.style.height = Math.ceil(d.height) + 'px';
});


//#### colts fourth down ####

(function colts() {
  const fig = $('#colts'), go = $('#colts-go'), kick = $('#colts-kick'), pc = $('#p-convert'), pm = $('#p-make');
  const W = { convert: .75, stopped: .43, make: .71, miss: .45 };
  const OPT = { go: '#2e7d55', kick: '#a6761d' };
  const field = fig.querySelector('.cf-field');

  //the field, Indianapolis driving left to right: ball at Houston's 36, the kick from the 43 to the posts
  responsive(field, W => {
    const H = W < 560 ? 86 : 104, ez = 10, x = yd => (yd + ez) / (100 + 2 * ez) * W, top = 18, bot = H - 4;
    const s = newSvg(field, W, H, 'Field: the Colts face fourth and inches at the Houston 36. A field goal would be a 54-yard kick.');
    svg('rect', { x: 0, y: top, width: W, height: bot - top, rx: 6, fill: '#e9ece4' }, s);
    svg('rect', { x: 0, y: top, width: x(0), height: bot - top, rx: 6, fill: '#d7dde9' }, s);
    svg('rect', { x: x(100), y: top, width: W - x(100), height: bot - top, rx: 6, fill: '#ead6da' }, s);
    //end zone lettering runs sideways, like on a real field
    //below center, so the kick arc landing on the crossbar stays clear of it
    const cy = (top + bot) / 2 + 13;
    [['IND', x(-5), -90, '#002c5f'], ['HOU', x(104), 90, '#a71930']].forEach(([t, ex, rot, c]) =>
      label(s, 0, 4, t, { transform: `translate(${ex},${cy}) rotate(${rot})`, 'text-anchor': 'middle', 'font-weight': 800, 'font-size': 11, fill: c, 'letter-spacing': '.12em' }));
    for (let yd = 0; yd <= 100; yd += 10) {
      svg('line', { x1: x(yd), x2: x(yd), y1: top, y2: bot, stroke: '#fff', 'stroke-width': yd % 50 ? 1.2 : 2 }, s);
      if (yd && yd < 100 && W >= 480) label(s, x(yd), bot - 6, String(yd > 50 ? 100 - yd : yd), { 'text-anchor': 'middle', 'font-size': 10, fill: '#9aa392', 'font-weight': 600 });
    }
    const mid = (top + bot) / 2 - 4;
    //line of scrimmage and line to gain (inches)
    svg('line', { x1: x(64), x2: x(64), y1: top, y2: bot, stroke: '#1f3a5f', 'stroke-width': 2 }, s);
    svg('line', { x1: x(64.6), x2: x(64.6), y1: top, y2: bot, stroke: '#e3b505', 'stroke-width': 2 }, s);
    //plays: a short run past the line, the kick arcing to the posts
    const pg = svg('g', { class: 'play play-go' }, s);
    svg('path', { d: `M${x(62)} ${mid}L${x(69)} ${mid}`, stroke: OPT.go, 'stroke-width': 3, fill: 'none', 'stroke-linecap': 'round', 'marker-end': 'url(#cf-arrow)' }, pg);
    const defs = svg('defs', {}, s);
    const m = svg('marker', { id: 'cf-arrow', viewBox: '0 0 10 10', refX: 6, refY: 5, markerWidth: 5, markerHeight: 5, orient: 'auto' }, defs);
    svg('path', { d: 'M0 0L10 5L0 10Z', fill: OPT.go }, m);
    const pk = svg('g', { class: 'play play-kick' }, s);
    //goalpost from above: the crossbar on Houston's end line, centered between the sidelines, uprights at its ends
    const gx = x(110) - 3, gy = (top + bot) / 2 - 6, gh = 11;
    svg('path', { d: `M${gx} ${gy - gh}V${gy + gh}`, stroke: '#c9a227', 'stroke-width': 3, 'stroke-linecap': 'round' }, s);
    for (const dy of [-gh, gh]) svg('circle', { cx: gx, cy: gy + dy, r: 2.6, fill: '#c9a227', stroke: '#fff', 'stroke-width': 1 }, s);
    const kx0 = x(57), kx1 = gx;
    svg('path', { d: `M${kx0} ${mid + 2}Q${(kx0 + kx1) / 2} ${top - 22} ${kx1} ${gy}`, stroke: OPT.kick, 'stroke-width': 2.5, fill: 'none', 'stroke-dasharray': '5 4' }, pk);
    svg('ellipse', { cx: x(64) - 1, cy: mid, rx: 7, ry: 4.5, fill: '#8a4b26', stroke: '#fff', 'stroke-width': 1 }, s);
    label(s, x(64) + 4, top - 6, 'HOU 36 · 4th & inches', { 'text-anchor': 'end', 'font-size': 11.5, 'font-weight': 700, fill: COL.ink });
    //over the top of the arc
    const apexY = (mid + 2) / 4 + (top - 22) / 2 + gy / 4;
    label(pk, (kx0 + kx1) / 2, apexY - 7, '54 yd', { 'text-anchor': 'middle', 'font-size': 11, 'font-weight': 700, fill: OPT.kick });
  });
  const active = k => { field.dataset.active = k || ''; };
  for (const c of [go, kick]) {
    c.addEventListener('pointerenter', () => active(c.dataset.opt));
    c.addEventListener('focusin', () => active(c.dataset.opt));
    c.addEventListener('pointerleave', () => active(''));
    c.addEventListener('focusout', () => active(''));
  }

  function fill(card, input, wp, branches, lose, edge) {
    card.querySelector('output').textContent = input.value + '%';
    card.querySelector('.total').replaceChildren(pct(wp, 0), html('small', { textContent: 'win chance' }));
    const [a, b] = card.querySelectorAll('.stack i');
    a.style.width = pct(branches[0][1] * branches[0][2]); b.style.width = pct(branches[1][1] * branches[1][2]);
    card.classList.toggle('loser', lose);
    card.querySelector('.opt-badge').textContent = !lose && edge > 0 ? `+${edge} ${edge === 1 ? 'point' : 'points'}` : '';
    card.querySelector('ul').replaceChildren(...branches.map(([name, p, w], i) => {
      const k = html('span', { className: 'k' });
      k.style.background = i ? `color-mix(in srgb, var(--opt) 38%, #fff)` : 'var(--opt)';
      return html('li', {}, k,
        html('span', {}, html('b', { textContent: name }), ' ', html('span', { className: 'math', textContent: `${Math.round(100 * p)}% × ${Math.round(100 * w)}%` })),
        html('span', { className: 'res', textContent: pct(p * w) }));
    }));
  }
  function update() {
    const c = pc.value / 100, m = pm.value / 100;
    const goWp = c * W.convert + (1 - c) * W.stopped, kickWp = m * W.make + (1 - m) * W.miss;
    //the badge's gap, from the shown (whole-number) totals
    const edge = Math.abs(Math.round(100 * goWp) - Math.round(100 * kickWp));
    fill(go, pc, goWp, [['Convert', c, W.convert], ['Get stopped', 1 - c, W.stopped]], goWp < kickWp, edge);
    fill(kick, pm, kickWp, [['Make', m, W.make], ['Miss', 1 - m, W.miss]], kickWp < goWp, edge);
  }
  pc.addEventListener('input', () => { active('go'); update(); });
  pm.addEventListener('input', () => { active('kick'); update(); });
  $('#colts-reset').addEventListener('click', () => { pc.value = 81; pm.value = 42; update(); });
  update();
})();


//#### follow a possession ####

(function possession() {
  const fig = $('#possession');
  const START = { you: 102, opp: 100, clock: '0:40' };
  //one nbasim-style event per outcome, so the court plays it like the game does
  const ev = (e, r, fta, ftm) => ({ p: [4], c: ['0:20'], o: [1], to: [0], e: [e], r: [r], fta: [fta], ftm: [ftm] });
  const OUT = {
    make: { you: 104, opp: 100, clock: '0:20.4', text: 'You score. Opponent ball.', ev: ev('fg2_make', '', 0, 0) },
    miss: { you: 102, opp: 100, clock: '0:23.4', text: 'Your team gets the rebound.', ev: ev('fg2_miss', 'o', 0, 0) },
    foul: { you: 103, opp: 100, clock: '0:21.1', text: 'You make one of two free throws. Opponent ball.', ev: ev('foul_shoot2', '', 2, 1) }
  };
  const court = window.Court ? Court.mount($('#pos-court')) : null;
  const board = k => fig.querySelector(`[data-k="${k}"]`);
  const result = fig.querySelector('.pos-result');
  function show(state, o) {
    for (const k of ['you', 'opp', 'clock']) {
      board(k).textContent = state[k];
      board(k).classList.toggle('changed', !!o && state[k] !== START[k]);
    }
    if (!o) { result.textContent = 'Choose an outcome from the simulator'; return; }
    result.replaceChildren(html('b', { textContent: `${o.you}–${o.opp}` }), ` ${o.clock} left. ${o.text}`);
  }
  const group = fig.querySelector('.choice');
  group.addEventListener('click', e => {
    const b = e.target.closest('button');
    if (!b) return;
    press(group, b);
    const o = OUT[b.dataset.o];
    show(START, null);
    result.textContent = '…';
    if (!court) { show(o, o); return; }
    court.setup(1);
    court.play(o.ev, 0, 1125, () => show(o, o));
  });
  $('#pos-reset').addEventListener('click', () => { press(group, null); if (court) court.setup(1); show(START, null); });
})();


//#### notable plays: the win probability model before and after ####

(function notable() {
  const fig = $('#notable'), group = fig.querySelector('.picker');
  const PRESETS = [
    { button: 'Kyrie Irving', title: 'Kyrie Irving’s go-ahead three', game: '2016 Finals · Game 7 · 0:53 left', team: 'Cleveland',
      portrait: 'kyrie', logos: ['cle', 'gsw'], matchup: ['Cleveland Cavaliers', 'Golden State Warriors'], color: '#860038', side: 'away', secs: 53,
      before: 0, after: -3, scores: ['89–89', 'CLE 92–89'], source: 'https://www.nba.com/watch/video/top-finals-moments-kyrie-irvings-clutch-three' },
    { button: 'OG Anunoby', title: 'OG Anunoby’s tip-in', game: '2026 Finals · Game 4 · 0:02.1 left', team: 'New York',
      portrait: 'og', logos: ['nyk', 'sas'], matchup: ['New York Knicks', 'San Antonio Spurs'], color: COL.nyk, side: 'home', secs: 2.1,
      before: -1, after: 1, scores: ['NYK down 1', 'NYK up 1'], source: 'https://www.nba.com/news/turning-point-spurs-knicks-game-4' },
    { button: 'Ray Allen', title: 'Ray Allen’s tying three', game: '2013 Finals · Game 6 · 0:05.2 left', team: 'Miami',
      portrait: 'ray', logos: ['mia', 'sas'], matchup: ['Miami Heat', 'San Antonio Spurs'], color: '#98002e', side: 'home', secs: 5.2,
      before: -3, after: 0, scores: ['MIA down 3', 'Tied'], source: 'https://www.nba.com/watch/video/top-finals-moments-ray-allens-clutch-three' }
  ];
  const AWAY = '#a9a9a3', ANIM = 900;
  const reduced = () => matchMedia('(prefers-reduced-motion: reduce)').matches;
  let model = null, failed = false, selected = 0, custom = false, homeBall = 1, anim = 0, shownHome = null;

  //the article's ensemble: inputs [home margin, home spread, seconds left, home ball], min-max scaled
  function winProb(margin, spread, seconds, ball) {
    const inputs = [margin, spread, seconds, ball].map((v, i) => clamp((v - model.min[i]) / (model.max[i] - model.min[i]), 0, 1));
    let sum = 0;
    for (const net of model.nets) {
      let h = inputs;
      net.forEach((layer, j) => {
        const o = layer.b.slice();
        for (let i = 0; i < h.length; i++) for (let k = 0; k < o.length; k++) o[k] += h[i] * layer.W[i][k];
        h = o.map(v => j < net.length - 1 ? Math.max(0, v) : 1 / (1 + Math.exp(-v)));
      });
      sum += h[0];
    }
    return sum / model.nets.length;
  }
  const fmtP = p => p === 0 || p === 1 ? `${p * 100}%` : p < 0.0005 ? '<0.1%' : p > 0.9995 ? '>99.9%' : pct(p);
  const ease = t => 1 - (1 - t) ** 3;
  //run f(0..1) over ms, or straight to 1 with reduced motion
  function animate(ms, f) {
    cancelAnimationFrame(anim);
    if (reduced() || !ms) { f(1); return; }
    const t0 = performance.now();
    const tick = now => { const g = clamp((now - t0) / ms, 0, 1); f(ease(g)); if (g < 1) anim = requestAnimationFrame(tick); };
    tick(t0);
  }

  //one 0-100% track for a team's win chance, its logo (or name) on the left, the other side's on the right.
  //o: { value, before (optional), color, left, right: logo file or text, top, bottom: marker labels }
  function meter(node, o) {
    const W = Math.max(node.clientWidth || 600, 240), end = o.logos ? 40 : 52, x0 = end + 8, x1 = W - end - 8, H = 104, y = 46, th = 16;
    const x = v => x0 + v * (x1 - x0);
    const s = newSvg(node, W, H, o.aria);
    //ends: team logos, or Home / Away
    [[o.left, end / 2], [o.right, W - end / 2]].forEach(([e, cx]) => {
      if (o.logos) svg('image', { href: `assets/logos/${e}.svg`, x: cx - 17, y: y + th / 2 - 17, width: 34, height: 34 }, s);
      else label(s, cx, y + th / 2 + 5, e, { 'text-anchor': 'middle', 'font-weight': 700, 'font-size': 13, fill: COL.ink });
    });
    svg('rect', { x: x0, y, width: x1 - x0, height: th, rx: th / 2, fill: '#e2e2dc' }, s);
    const clip = svg('clipPath', { id: `np-clip-${o.id}` }, svg('defs', {}, s));
    svg('rect', { x: x0, y, width: x1 - x0, height: th, rx: th / 2 }, clip);
    const g = svg('g', { 'clip-path': `url(#np-clip-${o.id})` }, s);
    //with a before value: faded up to it, then the gain in solid (or a lighter band for a loss)
    if (o.before == null) svg('rect', { x: x0, y, width: Math.max(0, x(o.value) - x0), height: th, fill: o.color }, g);
    else {
      const lo = Math.min(o.before, o.value), hi = Math.max(o.before, o.value);
      svg('rect', { x: x0, y, width: Math.max(0, x(lo) - x0), height: th, fill: tint(o.color, .55) }, g);
      svg('rect', { x: x(lo), y, width: x(hi) - x(lo), height: th, fill: o.value >= o.before ? o.color : tint(o.color, .85) }, g);
    }
    //even odds
    svg('line', { x1: x(.5), x2: x(.5), y1: y - 5, y2: y + th + 5, stroke: COL.ink, 'stroke-width': 1, 'stroke-dasharray': '2 2', opacity: .45 }, s);
    const anchor = v => x(v) < x0 + 50 ? 'start' : x(v) > x1 - 50 ? 'end' : 'middle';
    const tag = (v, ty, name, bold) => {
      const t = label(s, x(v), ty, '', { 'text-anchor': anchor(v), 'font-size': 13, fill: COL.muted });
      const a = svg('tspan', {}, t); a.textContent = name + ' ';
      const b = svg('tspan', { 'font-weight': 700, fill: COL.ink, 'font-size': bold ? 15 : 13 }, t); b.textContent = fmtP(v);
    };
    if (o.before != null) {
      svg('line', { x1: x(o.before), x2: x(o.before), y1: y + th, y2: y + th + 9, stroke: COL.ink2, 'stroke-width': 1.5 }, s);
      tag(o.before, y + th + 26, o.bottom, false);
    }
    svg('circle', { cx: x(o.value), cy: y + th / 2, r: 11, fill: '#fff', stroke: o.color, 'stroke-width': 4 }, s);
    if (o.top) tag(o.value, y - 14, o.top, true);
  }

  const k = attr => fig.querySelector(`[data-k="${attr}"]`);
  function paintCase(animated) {
    const p = PRESETS[selected], panel = fig.querySelector('[data-panel="preset"]');
    panel.style.setProperty('--team-tint', tint(p.color, .82));
    k('title').textContent = p.title;
    k('game').textContent = p.game;
    panel.querySelector('.portrait').src = `assets/portraits/${p.portrait}.webp`;
    ['team', 'opp'].forEach((a, i) => { k(a).src = `assets/logos/${p.logos[i]}.svg`; k(a).alt = p.matchup[i]; });
    k('explainer').textContent = 'Assumes evenly matched teams.';
    k('replay').href = p.source;
    const node = panel.querySelector('.chart');
    if (!model) {
      k('swing').textContent = ''; k('cap').textContent = '';
      node.textContent = failed ? 'Model unavailable.' : 'Loading model…';
      return;
    }
    const home = p.side === 'home';
    const a = winProb(p.before, 0, p.secs, Number(home)), b = winProb(p.after, 0, p.secs, Number(!home));
    const [before, after] = home ? [a, b] : [1 - a, 1 - b];
    //from the shown (rounded) values, so the swing matches the percents beside it
    const swing = Math.round(1000 * after) / 1000 - Math.round(1000 * before) / 1000;
    k('cap').replaceChildren(`${p.team} win chance `, html('b', { textContent: fmtP(before) }), ' → ', html('b', { textContent: fmtP(after) }));
    animate(animated ? ANIM : 0, t => {
      const v = before + (after - before) * t;
      k('swing').replaceChildren(`${swing >= 0 ? '+' : '−'}${Math.abs(100 * swing * t).toFixed(1)}`, html('small', { textContent: 'points' }));
      meter(node, { id: 'case', value: v, before, color: p.color, logos: true, left: p.logos[0], right: p.logos[1],
        top: `After · ${p.scores[1]}`, bottom: `Before · ${p.scores[0]}`,
        aria: `${p.team} win chance: ${fmtP(before)} before (${p.scores[0]}), ${fmtP(after)} after (${p.scores[1]})` });
    });
  }

  const form = fig.querySelector('.np-form');
  const out = n => form.querySelector(`[data-o="${n}"]`);
  function paintCustom(animated) {
    const f = form.elements, node = fig.querySelector('[data-panel="custom"] .chart');
    const seconds = +f.seconds.value, margin = +f.margin.value, spread = +f.spread.value;
    const q = seconds > 0 ? Math.min(4, 4 - Math.floor((seconds - 1) / 720)) : 4;
    out('seconds').textContent = `${fmt(seconds)} · Q${q} ${clock(seconds - (4 - q) * 720)}`;
    out('margin').textContent = margin === 0 ? 'Tied' : `Home ${margin > 0 ? 'up' : 'down'} ${Math.abs(margin)}`;
    out('spread').textContent = spread === 0 ? 'Even' : `Home ${spread > 0 ? 'favored' : 'underdog'} by ${Math.abs(spread)}`;
    if (!model) { k('home').textContent = ''; node.textContent = failed ? 'Model unavailable.' : 'Loading model…'; return; }
    if (seconds === 0 && margin === 0) { k('home').textContent = 'OT'; node.textContent = 'Tied at the buzzer. Overtime.'; shownHome = null; return; }
    const target = seconds === 0 ? Number(margin > 0) : winProb(margin, spread, seconds, homeBall);
    const from = shownHome ?? target;
    animate(animated && from !== target ? 260 : 0, t => {
      const v = from + (target - from) * t;
      shownHome = v;
      k('home').textContent = fmtP(t === 1 ? target : v);
      meter(node, { id: 'custom', value: v, color: COL.ink, left: 'Home', right: 'Away', aria: `Home win chance ${fmtP(target)}` });
    });
  }
  function paint(animated) { if (custom) paintCustom(animated); else paintCase(animated); }

  //picker: a portrait chip per play, then Custom
  const ICON = '<svg width="16" height="16" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round"><path d="M2 4h12M2 8h12M2 12h12"/><circle cx="5" cy="4" r="1.7" fill="currentColor"/><circle cx="11" cy="8" r="1.7" fill="currentColor"/><circle cx="7" cy="12" r="1.7" fill="currentColor"/></svg>';
  group.replaceChildren(...PRESETS.map((p, i) => {
    const av = html('img', { className: 'av', src: `assets/portraits/${p.portrait}.webp`, alt: '' });
    av.style.setProperty('--team-tint', tint(p.color, .82));
    const b = html('button', { type: 'button' }, av, p.button);
    b.setAttribute('aria-pressed', String(i === 0));
    return b;
  }), (() => {
    const av = html('span', { className: 'av icon' }); av.innerHTML = ICON;
    const b = html('button', { type: 'button' }, av, 'Custom');
    b.setAttribute('aria-pressed', 'false');
    return b;
  })());
  group.addEventListener('click', e => {
    const b = e.target.closest('button');
    if (!b) return;
    const i = [...group.children].indexOf(b);
    custom = i === PRESETS.length;
    if (!custom) selected = i;
    press(group, b);
    fig.querySelector('[data-panel="preset"]').hidden = custom;
    fig.querySelector('[data-panel="custom"]').hidden = !custom;
    shownHome = null;
    paint(true);
  });
  form.addEventListener('submit', e => e.preventDefault());
  form.addEventListener('input', () => paintCustom(false));
  const ball = form.querySelector('.seg');
  ball.addEventListener('click', e => {
    const b = e.target.closest('button');
    if (!b) return;
    press(ball, b);
    homeBall = +b.dataset.ball;
    paintCustom(true);
  });
  let w = 0;
  new ResizeObserver(() => { if (fig.clientWidth !== w) { w = fig.clientWidth; paint(false); } }).observe(fig);
  //animate the first play when it scrolls into view
  let seen = false;
  new IntersectionObserver((es, io) => { if (!es[0].isIntersecting) return; seen = true; io.disconnect(); if (model) paint(true); }, { threshold: .4 }).observe(fig);
  fetch('make-the-call/wp_model.json')
    .then(r => { if (!r.ok) throw new Error('model not found'); return r.json(); })
    .then(m => { if (!(Array.isArray(m.nets) && m.nets.length === 20 && m.min?.length === 4)) throw new Error('invalid model'); model = m; paint(seen); })
    .catch(err => { console.error(err); failed = true; paint(false); });
})();


//#### what happens after a two or a three (up 2, 0:40) ####

//[frequency, win chance after, contribution]. from the article's 50,000-attempt simulation.
//label: the outcome chart's wording; short: the shot choice table's
const OUTCOMES = [
  { label: 'Make without a foul', short: 'Made basket', two: [.432, .943, .4075], three: [.353, .970, .3423] },
  { label: 'Make and get fouled', short: 'And-one', two: [.037, .965, .0356], three: [.003, .980, .0032] },
  { label: 'Fouled on a miss', short: 'Fouled on miss', two: [.116, .917, .1060], three: [.010, .949, .0098] },
  { label: 'Miss, your team rebounds', short: 'Miss, own rebound', two: [.132, .877, .1160], three: [.158, .882, .1390] },
  { label: 'Miss, opponent rebounds', short: 'Miss, opponent rebound', two: [.283, .785, .2222], three: [.476, .785, .3735] }
];
const TOTAL = { two: .887, three: .868 };

(function outcomeBars() {
  const fig = $('#outcomes'), node = fig.querySelector('.chart'), group = fig.querySelector('.seg');
  const order = [0, 4, 3, 2, 1];
  let shot = 'two';
  const draw = responsive(node, W => {
    const labelW = Math.min(190, Math.round(W * 0.42)), right = 54, rowH = 34, barH = 18, top = 4;
    const H = top + order.length * rowH + 24;
    const s = newSvg(node, W, H, `Share of simulated ${shot === 'two' ? 'two' : 'three'}-point attempts by outcome`);
    const x = v => labelW + v / 0.5 * (W - labelW - right);
    for (const t of [0, .25, .5]) {
      svg('line', { x1: x(t), x2: x(t), y1: top, y2: H - 22, stroke: t ? COL.grid : '#bdbdb7' }, s);
      label(s, x(t), H - 6, pct(t, 0), { 'text-anchor': 'middle', fill: COL.muted });
    }
    order.forEach((i, r) => {
      const o = OUTCOMES[i], [f, w] = o[shot], y = top + r * rowH;
      label(s, labelW - 10, y + rowH / 2 + 4, o.label, { 'text-anchor': 'end', fill: COL.ink, 'font-size': 13 });
      svg('path', { d: barPath(x(0), Math.max(x(f), x(0) + 1), y + (rowH - barH) / 2, barH), fill: shotCol(shot) }, s);
      label(s, x(f) + 6, y + rowH / 2 + 4, pct(f), { fill: COL.ink, 'font-weight': 700, 'font-size': 13 });
      const hit = svg('rect', { x: 0, y, width: W, height: rowH, fill: 'transparent' }, s);
      const lines = () => [{ text: o.label, cls: 'dim' }, { text: `${pct(f)} of attempts`, cls: 'strong', key: shotCol(shot) },
        { text: `About ${fmt(Math.round(f * 50000))} of 50,000 · win chance after: ${pct(w)}` }];
      hit.addEventListener('pointermove', e => tip.show(e.clientX, e.clientY, lines()));
      hit.addEventListener('pointerleave', tip.hide);
    });
  });
  group.addEventListener('click', e => {
    const b = e.target.closest('button');
    if (!b) return;
    shot = b.dataset.shot;
    press(group, b);
    fig.querySelector('h3').textContent = `If you shoot a ${shot}, what happens next?`;
    fig.querySelector('.sub').textContent = `Share of 50,000 simulated ${shot}-point attempts · Up 2 with 0:40 left`;
    draw();
  });
})();


//#### win chance by shot choice ####

(function shotChoice() {
  const fig = $('#shot-choice'), node = fig.querySelector('.chart'), group = fig.querySelector('.choice');
  const TEXT = {
    two: ['The two is ahead by 1.9 percentage points.', ' It goes in more often and draws more fouls.'],
    three: ['A made three takes win chance to 97.0%.', ' But more misses end in a defensive rebound.']
  };
  let shot = 'two';
  function table() {
    fig.querySelector('tbody').replaceChildren(...OUTCOMES.map(o => {
      const [f, w, c] = o[shot];
      return html('tr', {}, html('td', { textContent: o.short }), html('td', { textContent: pct(f) }),
        html('td', { textContent: pct(w) }), html('td', { textContent: pct(c, 2) }));
    }));
    fig.querySelector('tfoot').replaceChildren(html('tr', {}, html('td', { textContent: `Shoot a ${shot}` }),
      html('td', { textContent: '100%' }), html('td'), html('td', { textContent: pct(TOTAL[shot]) })));
    fig.querySelector('.readout').replaceChildren(html('b', { textContent: TEXT[shot][0] }), TEXT[shot][1]);
  }
  const draw = responsive(node, W => {
    const labelW = 96, right = 58, top = 26, rowH = 34, barH = 24;
    const H = top + 2 * rowH + 26;
    const s = newSvg(node, W, H, 'Each outcome’s contribution to win chance, a two versus a three');
    const x = v => labelW + v * (W - labelW - right);
    for (const t of [0, .25, .5, .75, 1]) {
      svg('line', { x1: x(t), x2: x(t), y1: top - 4, y2: H - 22, stroke: COL.grid }, s);
      label(s, x(t), H - 6, pct(t, 0), { 'text-anchor': 'middle', fill: COL.muted });
    }
    ['two', 'three'].forEach((k, r) => {
      const y = top + r * rowH + (rowH - barH) / 2, on = k === shot;
      const base = on ? shotCol(k) : tint(shotCol(k), .6);
      label(s, labelW - 10, y + barH / 2 + 4, `Shoot a ${k}`, { 'text-anchor': 'end', fill: COL.ink, 'font-size': 13, 'font-weight': on ? 700 : 400 });
      let acc = 0;
      OUTCOMES.forEach((o, i) => {
        const [f, w, c] = o[k], x0 = x(acc), x1 = x(acc + c);
        acc += c;
        const last = i === OUTCOMES.length - 1;
        const seg = last ? svg('path', { d: barPath(x0, x1, y, barH), fill: base }, s)
          : svg('rect', { x: x0, y, width: Math.max(0, x1 - x0 - 2), height: barH, fill: base }, s);
        if (x1 - x0 > 40) label(s, (x0 + x1) / 2 - 1, y + barH / 2 + 4, pts(c), {
          'text-anchor': 'middle', fill: onFill(base), 'font-size': 11.5, 'pointer-events': 'none' });
        const lines = [{ text: `Shoot a ${k} · ${o.short}`, cls: 'dim' }, { text: `${pts(c, 2)} points of win chance`, cls: 'strong', key: shotCol(k) },
          { text: `${pct(f)} of attempts × ${pct(w)} win chance` }];
        seg.addEventListener('pointermove', e => tip.show(e.clientX, e.clientY, lines));
        seg.addEventListener('pointerleave', tip.hide);
      });
      label(s, x(TOTAL[k]) + 6, y + barH / 2 + 4, pct(TOTAL[k]), { fill: COL.ink, 'font-weight': 700, 'font-size': 13 });
    });
    svg('line', { x1: x(.848), x2: x(.848), y1: top - 8, y2: top + 2 * rowH, stroke: COL.ink, 'stroke-dasharray': '3 3' }, s);
    label(s, x(.848), top - 12, 'Before the shot: 84.8%', { 'text-anchor': 'end', fill: COL.ink2, 'font-size': 11.5 });
  });
  group.addEventListener('click', e => {
    const b = e.target.closest('button');
    if (!b) return;
    shot = b.dataset.shot;
    press(group, b);
    table();
    draw();
  });
  table();
})();


//#### charts that need data ####

const load = f => fetch(`data/${f}.json`).then(r => { if (!r.ok) throw new Error(`${f}: ${r.status}`); return r.json(); });
Promise.all(['ewp_grid', 'knicks_spurs', 'shot_counts', 'zone_shots'].map(load))
  .then(([grid, game, counts, zones]) => {
    gameChart(game);
    const spot = spotState(grid);
    recMap(spot);
    explorer(spot);
    peaks(spot);
    const mix = shotMix(spot, counts);
    zoneChart(zones, mix);
  })
  .catch(err => {
    console.error(err);
    $$('.chart:empty').forEach(n => { n.textContent = 'Chart data failed to load. Serve this page over http(s), not file://.'; });
  });


//#### knicks at spurs, game 4 ####

function gameChart(game) {
  const fig = $('#game-wp'), node = fig.querySelector('.chart');
  const homeIsSpurs = game.home === 'SA';
  //[seconds left, spurs wp, spurs score, knicks score, quarter, play]
  const plays = game.plays.map(([s, wp, hs, as, q, , text]) => [s, homeIsSpurs ? wp : 1 - wp,
    homeIsSpurs ? hs : as, homeIsSpurs ? as : hs, q, text]);
  const last = plays[plays.length - 1];
  const spursWon = homeIsSpurs ? game.home_win === 1 : game.home_win === 0;
  plays.push([0, spursWon ? 1 : 0, last[2], last[3], 4, 'Final']);
  const qClock = (s, q) => {
    const qs = s - (4 - q) * 720;
    return qs < 60 && qs % 1 ? `0:${qs.toFixed(1).padStart(4, '0')}` : clock(qs);
  };
  const lines = p => [
    { text: p[5] === 'Final' ? 'Final' : `Q${p[4]} · ${qClock(p[0], p[4])}`, cls: 'dim' },
    { text: `Spurs ${pct(p[1])}`, cls: 'strong', key: p[1] >= .5 ? COL.sas : COL.nyk },
    { text: `Knicks ${p[3]}, Spurs ${p[2]}` },
    ...(p[5] && p[5] !== 'Final' ? [{ text: p[5], cls: 'dim' }] : [])
  ];

  let s, x, y, cross, dot, idx = -1;
  //the line draws itself left to right the first time the chart scrolls into view
  let prog = 0, reveal = null, lead = null, revealPw = 0, revealL = 0;
  const reduced = () => matchMedia('(prefers-reduced-motion: reduce)').matches;
  function setProg(f) {
    prog = f;
    if (!reveal) return;
    reveal.setAttribute('width', revealL + f * revealPw);
    if (f > 0 && f < 1) {
      const p = plays[nearest(2880 * (1 - f))];
      lead.setAttribute('cx', x(p[0])); lead.setAttribute('cy', y(p[1]));
      lead.setAttribute('fill', p[1] >= .5 ? COL.sas : COL.nyk);
      lead.style.display = '';
    } else lead.style.display = 'none';
  }
  function play() {
    if (reduced()) { setProg(1); return; }
    const t0 = performance.now(), ms = 2200, ease = t => t < .5 ? 2 * t * t : 1 - (-2 * t + 2) ** 2 / 2;
    const tick = now => { const g = clamp((now - t0) / ms, 0, 1); setProg(ease(g)); if (g < 1) requestAnimationFrame(tick); };
    requestAnimationFrame(tick);
  }
  new IntersectionObserver((es, io) => { if (es[0].isIntersecting) { io.disconnect(); play(); } }, { threshold: .5 }).observe(node);
  function focus(i, anchored) {
    idx = clamp(i, 0, plays.length - 1);
    const p = plays[idx], px = x(p[0]), py = y(p[1]);
    cross.setAttribute('x1', px); cross.setAttribute('x2', px); cross.style.display = '';
    dot.setAttribute('cx', px); dot.setAttribute('cy', py); dot.style.display = '';
    dot.setAttribute('fill', p[1] >= .5 ? COL.sas : COL.nyk);
    if (anchored) tipAt(s, px, py, lines(p));
  }
  function clear() { cross.style.display = dot.style.display = 'none'; tip.hide(); }
  //nearest play to a time; ties go to the last play at that second
  function nearest(sec) {
    let best = 0;
    for (let i = 0; i < plays.length; i++) if (Math.abs(plays[i][0] - sec) <= Math.abs(plays[best][0] - sec)) best = i;
    return best;
  }

  responsive(node, W => {
    const H = W < 560 ? 230 : 290, L = 40, R = 10, T = 10, B = 26, pw = W - L - R, ph = H - T - B;
    s = newSvg(node, W, H, 'Spurs win probability over the game. The Spurs were favored for most of it; the Knicks won 107–106.');
    s.setAttribute('tabindex', '0');
    x = v => L + (2880 - v) / 2880 * pw;
    y = v => T + (1 - v) * ph;
    for (const q of [2160, 1440, 720]) svg('line', { x1: x(q), x2: x(q), y1: T, y2: T + ph, stroke: COL.grid }, s);
    for (const v of [0, 1]) svg('line', { x1: L, x2: L + pw, y1: y(v), y2: y(v), stroke: COL.grid }, s);
    [['100%', 1], ['50%', .5], ['0%', 0]].forEach(([t, v]) => label(s, L - 8, y(v) + 4, t, { 'text-anchor': 'end', fill: COL.muted }));
    ['1st', '2nd', '3rd', '4th'].forEach((t, i) => label(s, x(2880 - 360 - i * 720), H - 6, t,
      { 'text-anchor': 'middle', fill: COL.ink2, 'font-weight': 700 }));

    const line = plays.map((p, i) => `${i ? 'L' : 'M'}${x(p[0]).toFixed(1)},${y(p[1]).toFixed(1)}`).join('');
    const area = `${line}L${x(0)},${y(.5)}L${x(2880)},${y(.5)}Z`;
    const defs = svg('defs', {}, s);
    svg('rect', { x: 0, y: 0, width: W, height: y(.5) }, svg('clipPath', { id: 'gw-top' }, defs));
    svg('rect', { x: 0, y: y(.5), width: W, height: H }, svg('clipPath', { id: 'gw-bot' }, defs));
    revealL = L; revealPw = pw;
    reveal = svg('rect', { x: 0, y: 0, width: L + prog * pw, height: H }, svg('clipPath', { id: 'gw-reveal' }, defs));
    const shown = svg('g', { 'clip-path': 'url(#gw-reveal)' }, s);
    svg('path', { d: area, fill: tint(COL.sas, .86), 'clip-path': 'url(#gw-top)' }, shown);
    svg('path', { d: area, fill: tint(COL.nyk, .84), 'clip-path': 'url(#gw-bot)' }, shown);
    svg('line', { x1: L, x2: L + pw, y1: y(.5), y2: y(.5), stroke: '#b5b5af' }, s);
    const lines2 = svg('g', { 'clip-path': 'url(#gw-reveal)' }, s);
    svg('path', { d: line, fill: 'none', stroke: COL.sas, 'stroke-width': 2, 'stroke-linejoin': 'round', 'clip-path': 'url(#gw-top)' }, lines2);
    svg('path', { d: line, fill: 'none', stroke: COL.nyk, 'stroke-width': 2, 'stroke-linejoin': 'round', 'clip-path': 'url(#gw-bot)' }, lines2);
    lead = svg('circle', { r: 4.5, stroke: '#fff', 'stroke-width': 2, style: 'display:none' }, s);
    setProg(prog);
    cross = svg('line', { y1: T, y2: T + ph, stroke: COL.ink, 'stroke-width': 1, style: 'display:none' }, s);
    dot = svg('circle', { r: 5, stroke: '#fff', 'stroke-width': 2, style: 'display:none' }, s);
    const hit = svg('rect', { x: L, y: T, width: pw, height: ph, fill: 'transparent' }, s);
    hit.addEventListener('pointermove', e => {
      const [px] = pointerXY(s, e);
      focus(nearest(2880 * (1 - (px - L) / pw)), false);
      tip.show(e.clientX, e.clientY, lines(plays[idx]));
    });
    hit.addEventListener('pointerleave', clear);
    s.addEventListener('keydown', e => {
      const step = { ArrowRight: 1, ArrowLeft: -1, PageDown: 10, PageUp: -10 }[e.key];
      if (step) focus((idx < 0 ? 0 : idx) + step, true);
      else if (e.key === 'Home') focus(0, true);
      else if (e.key === 'End') focus(plays.length - 1, true);
      else return;
      e.preventDefault();
    });
    s.addEventListener('blur', clear);
    if (idx >= 0) focus(idx, false);
  });
}


//#### the eWP grid: map, explorer, peaks ####

//shared selection: one score and second, set from any of the three charts
function spotState(grid) {
  const byKey = new Map(grid.map(r => [r[0] * 1000 + r[1], r]));
  const st = {
    m: 2, s: 40, subs: [],
    cell: (m, s) => byKey.get(m * 1000 + s),
    //init: the first draw on page load, not a reader's pick
    set(m, s, init = false) { st.m = m; st.s = s; st.subs.forEach(f => f(init)); },
    grid
  };
  return st;
}
const cellColor = r => r[6] === 'neutral' ? COL.noCall : RAMP[r[6]][binOf(Math.abs(r[2]))];
//[better shot, edge, interval lo, interval hi, models agreeing]
function edgeOf(r) {
  const [, , net, lo, hi, sh3] = r, better = net > 0 ? '3' : '2';
  return better === '3' ? ['3', net, lo, hi, Math.round(20 * sh3)] : ['2', -net, -hi, -lo, Math.round(20 * (1 - sh3))];
}
function cellLines(r) {
  const [better, e, lo, hi, agree] = edgeOf(r);
  return [
    { text: `${marginLab(r[0])} · ${clock(r[1])} left`, cls: 'dim' },
    r[6] === 'neutral' ? { text: 'Too close to call', cls: 'strong' }
      : { text: `Shoot a ${r[6]}: +${pts(e)} pts`, cls: 'strong', key: shotCol(r[6]) },
    { text: `A ${better} adds ${pts(e)} (90%: ${pts(lo)} to ${pts(hi)})` },
    { text: `${agree} of 20 models favor a ${better}`, cls: 'dim' }
  ];
}

function recMap(spot) {
  const node = $('#rec-chart'), MARGINS = [5, 4, 3, 2, 1, 0, -1, -2, -3, -4, -5, -6, -7];

  //legend: biggest edge for a 2 ... too close ... biggest edge for a 3
  const key = (c, t) => { const k = html('span', { className: 'k' }, html('i'), t); k.firstChild.style.background = c; return k; };
  $('#rec-legend').replaceChildren(html('div', { className: 'legend' },
    html('span', { className: 'end', textContent: '← A 2 adds' }),
    ...[3, 2, 1, 0].map(i => key(RAMP[2][i], BINS[i])),
    key(COL.noCall, 'Too close'),
    ...[0, 1, 2, 3].map(i => key(RAMP[3][i], BINS[i])),
    html('span', { className: 'end', textContent: 'A 3 adds →' })));

  //the picked cell's outline stays hidden until the reader picks one (here or in the explorer)
  let geo = null, hover, pin, picked = false;
  function place(rect, m, s) {
    const { x, rowY, cw, rh } = geo;
    if (!MARGINS.includes(m)) { rect.style.display = 'none'; return; }
    rect.style.display = '';
    rect.setAttribute('x', x(s) - 1); rect.setAttribute('y', rowY(m) - 1);
    rect.setAttribute('width', Math.max(cw, 3) + 2); rect.setAttribute('height', rh + 2);
  }
  responsive(node, W => {
    const L = 64, R = 4, rh = W < 560 ? 18 : 24, H = MARGINS.length * rh + 26;
    const cw = (W - L - R) / 181;
    const x = s => L + (180 - s) * cw, rowY = m => MARGINS.indexOf(m) * rh;
    geo = { x, rowY, cw, rh, L };
    const s = newSvg(node, W, H, 'Map of the better shot by score and time remaining in the last 3 minutes');
    MARGINS.forEach(m => {
      label(s, L - 10, rowY(m) + rh / 2 + 4, marginLab(m), { 'text-anchor': 'end', fill: COL.ink, 'font-weight': 700 });
      //one rect per run of same-colored seconds
      let start = 180, col = cellColor(spot.cell(m, 180));
      for (let sec = 179; sec >= -1; sec--) {
        const c = sec >= 0 ? cellColor(spot.cell(m, sec)) : null;
        if (c !== col) {
          svg('rect', { x: x(start), y: rowY(m), width: (start - sec) * cw + 0.3, height: rh, fill: col }, s);
          start = sec; col = c;
        }
      }
    });
    //time grid: hairline every 15s, heavier every 30s; rows split the same way
    for (let t = 15; t < 180; t += 15) svg('line', { x1: x(t) + cw, x2: x(t) + cw, y1: 0, y2: MARGINS.length * rh,
      stroke: '#fff', 'stroke-width': t % 30 ? .5 : 1.4 }, s);
    MARGINS.slice(1).forEach((m, i) => svg('line', { x1: L, x2: W - R, y1: (i + 1) * rh, y2: (i + 1) * rh, stroke: '#fff', 'stroke-width': 1.4 }, s));
    for (let t = 180; t >= 0; t -= 30) label(s, x(t) + (t ? cw / 2 : cw), H - 6, clock(t),
      { 'text-anchor': t === 180 ? 'start' : t === 0 ? 'end' : 'middle', fill: COL.muted });
    pin = svg('rect', { fill: 'none', stroke: COL.ink, 'stroke-width': 2, rx: 2 }, s);
    hover = svg('rect', { fill: 'none', stroke: COL.ink, 'stroke-width': 1, rx: 2, style: 'display:none' }, s);
    if (picked) place(pin, spot.m, spot.s); else pin.style.display = 'none';

    const hit = svg('rect', { x: L, y: 0, width: W - L - R, height: MARGINS.length * rh, fill: 'transparent', style: 'cursor:pointer' }, s);
    const at = e => {
      const [px, py] = pointerXY(s, e);
      return [MARGINS[clamp(Math.floor(py / rh), 0, MARGINS.length - 1)], clamp(180 - Math.floor((px - L) / cw), 0, 180)];
    };
    hit.addEventListener('pointermove', e => {
      const [m, sec] = at(e);
      place(hover, m, sec);
      tip.show(e.clientX, e.clientY, cellLines(spot.cell(m, sec)));
    });
    hit.addEventListener('pointerleave', () => { hover.style.display = 'none'; tip.hide(); });
    hit.addEventListener('click', e => { const [m, sec] = at(e); spot.set(m, sec); });
  });
  spot.subs.push(init => { if (init) return; picked = true; if (geo) place(pin, spot.m, spot.s); });
}

function explorer(spot) {
  const fig = $('#explorer'), node = fig.querySelector('.chart');
  const sel = $('#ex-margin'), slider = $('#ex-secs'), out = fig.querySelector('output'), readout = fig.querySelector('.readout');
  for (let m = 10; m >= -10; m--) sel.append(html('option', { value: m, textContent: marginLab(m) }));
  sel.addEventListener('change', () => spot.set(+sel.value, spot.s));
  //slider runs left to right like the charts: 3:00 on the left, the buzzer on the right
  slider.addEventListener('input', () => spot.set(spot.m, 180 - slider.value));

  function text() {
    const r = spot.cell(spot.m, spot.s), [better, e, lo, hi, agree] = edgeOf(r);
    const head = html('b', { textContent: `${marginLab(spot.m)}, ${clock(spot.s)} left. ` });
    const range = ` (90% range ${pts(lo)} to ${pts(hi)}). ${agree} of 20 models agree.`;
    if (r[6] === 'neutral')
      readout.replaceChildren(head, `Too close to call: a ${better} adds `, html('b', { textContent: pts(e) }), ' points', range);
    else readout.replaceChildren(head, `Shoot a ${r[6]}. It adds `, html('b', { textContent: pts(e) }), ' points of win probability', range);
  }

  let geo = null, cross, dot, drawnFor = null;
  function moveCross() {
    if (!geo) return;
    const r = spot.cell(spot.m, spot.s);
    cross.setAttribute('x1', geo.x(spot.s)); cross.setAttribute('x2', geo.x(spot.s));
    dot.setAttribute('cx', geo.x(spot.s)); dot.setAttribute('cy', geo.y(r[2]));
    dot.setAttribute('fill', r[2] > 0 ? COL.three : COL.two);
  }
  const draw = responsive(node, W => {
    const L = 64, R = 4, T = 8, H = W < 560 ? 200 : 240, B = 32, ph = H - T - B, pw = W - L - R;
    const rows = []; for (let sec = 180; sec >= 0; sec--) rows.push(spot.cell(spot.m, sec));
    const yMax = Math.max(0.03, ...rows.map(r => Math.max(Math.abs(r[3]), Math.abs(r[4])))) * 1.08;
    const x = sec => L + (180 - sec) / 180 * pw, y = v => T + (yMax - v) / (2 * yMax) * ph;
    geo = { x, y };
    drawnFor = spot.m;
    const s = newSvg(node, W, H, `How much a 3 adds over a 2, second by second, ${marginLab(spot.m).toLowerCase()}`);
    const step = [0.01, 0.02, 0.05, 0.1, 0.2].find(v => yMax / v <= 3.5) || 0.2;
    for (let v = -Math.floor(yMax / step) * step; v <= yMax + 1e-9; v += step) {
      svg('line', { x1: L, x2: L + pw, y1: y(v), y2: y(v), stroke: Math.abs(v) < 1e-9 ? '#9d9d97' : COL.grid }, s);
      label(s, L - 8, y(v) + 4, Math.abs(v) < 1e-9 ? '0' : pct(Math.abs(v), 0), { 'text-anchor': 'end', fill: COL.muted });
    }
    for (const v of [0.01, -0.01]) svg('line', { x1: L, x2: L + pw, y1: y(v), y2: y(v), stroke: '#c9c9c3', 'stroke-dasharray': '2 3' }, s);
    //which side is which
    [[COL.three, '3 is better', T + 14], [COL.two, '2 is better', T + ph - 6]].forEach(([c, t, ty]) => {
      svg('rect', { x: L, y: ty - 9, width: 10, height: 10, rx: 2, fill: c }, s);
      label(s, L + 15, ty, t, { fill: COL.ink, 'font-weight': 700 });
    });
    const path = f => rows.map((r, i) => `${i ? 'L' : 'M'}${x(r[1]).toFixed(1)},${y(f(r)).toFixed(1)}`).join('');
    const band = path(r => r[4]) + rows.slice().reverse().map(r => `L${x(r[1]).toFixed(1)},${y(r[3]).toFixed(1)}`).join('') + 'Z';
    svg('path', { d: band, fill: COL.band }, s);
    const defs = svg('defs', {}, s);
    svg('rect', { x: 0, y: 0, width: W, height: y(0) }, svg('clipPath', { id: 'ex-up' }, defs));
    svg('rect', { x: 0, y: y(0), width: W, height: H }, svg('clipPath', { id: 'ex-dn' }, defs));
    const line = path(r => r[2]);
    svg('path', { d: line, fill: 'none', stroke: COL.three, 'stroke-width': 2, 'clip-path': 'url(#ex-up)' }, s);
    svg('path', { d: line, fill: 'none', stroke: COL.two, 'stroke-width': 2, 'clip-path': 'url(#ex-dn)' }, s);
    //strip: the map's call at each second
    const sy = T + ph + 5;
    rows.forEach(r => svg('rect', { x: x(r[1]) - pw / 362, y: sy, width: pw / 181 + .4, height: 5, fill: cellColor(r) }, s));
    for (let t = 180; t >= 0; t -= 30) label(s, x(t), H - 2, clock(t), { 'text-anchor': t === 180 ? 'start' : t === 0 ? 'end' : 'middle', fill: COL.muted });
    cross = svg('line', { y1: T, y2: sy + 5, stroke: COL.ink }, s);
    dot = svg('circle', { r: 5, stroke: '#fff', 'stroke-width': 2 }, s);
    moveCross();
    const hit = svg('rect', { x: L, y: T, width: pw, height: ph + 10, fill: 'transparent', style: 'cursor:crosshair' }, s);
    hit.addEventListener('pointermove', e => {
      const [px] = pointerXY(s, e);
      spot.set(spot.m, clamp(Math.round(180 - (px - L) / pw * 180), 0, 180));
      tip.show(e.clientX, e.clientY, cellLines(spot.cell(spot.m, spot.s)));
    });
    hit.addEventListener('pointerleave', tip.hide);
  });
  spot.subs.push(() => {
    sel.value = spot.m;
    slider.value = 180 - spot.s;
    out.textContent = clock(spot.s);
    slider.setAttribute('aria-valuetext', `${clock(spot.s)} left`);
    text();
    if (drawnFor !== spot.m) draw(); else moveCross();
  });
  spot.set(spot.m, spot.s, true);
}

function peaks(spot) {
  const fig = $('#peaks'), node = fig.querySelector('.chart');
  const recs = spot.grid.filter(r => r[6] !== 'neutral');
  const ms = recs.map(r => r[0]);
  const rows = [];
  for (let m = Math.max(...ms); m >= Math.min(...ms); m--) {
    const mine = recs.filter(r => r[0] === m);
    const best = mine.length ? mine.reduce((a, b) => Math.abs(b[2]) > Math.abs(a[2]) ? b : a) : null;
    rows.push({ m, r: best });
  }
  const whenLab = sec => sec === 0 ? 'the buzzer' : `${clock(sec)} left`;
  fig.querySelector('tbody').replaceChildren(...rows.map(({ m, r }) => {
    if (!r) return html('tr', {}, html('td', { textContent: marginLab(m) }), html('td', { textContent: 'No reliable edge', colSpan: 4 }));
    const [better, e, lo, hi] = edgeOf(r);
    return html('tr', {}, html('td', { textContent: marginLab(m) }), html('td', { textContent: `A ${better}` }),
      html('td', { textContent: '+' + pct(e) }), html('td', { textContent: `${pts(lo)} to ${pts(hi)}` }), html('td', { textContent: whenLab(r[1]) }));
  }));

  responsive(node, W => {
    const L = 70, R = 8, T = 30, rowH = 32, barH = 14, H = T + rows.length * rowH + 24;
    const pw = W - L - R, cx = L + pw / 2, narrow = W < 560;
    const pad = Math.min(narrow ? 52 : 118, pw * 0.3);
    const maxAbs = Math.max(...rows.filter(d => d.r).map(d => Math.max(Math.abs(d.r[3]), Math.abs(d.r[4]))));
    const x = v => cx + v / maxAbs * (pw / 2 - pad);
    const s = newSvg(node, W, H, 'Largest win probability edge from picking the better shot, at each score');
    for (let v = -0.2; v <= 0.2001; v += 0.05) {
      if (Math.abs(v) > maxAbs * 1.05) continue;
      svg('line', { x1: x(v), x2: x(v), y1: T - 4, y2: H - 22, stroke: Math.abs(v) < 1e-9 ? '#9d9d97' : COL.grid }, s);
      //narrow charts: label every 10% so the labels don't run together
      if (W >= 520 || Math.round(Math.abs(v) * 100) % 10 === 0) label(s, x(v), H - 6, pct(Math.abs(v), 0), { 'text-anchor': 'middle', fill: COL.muted });
    }
    [[COL.two, '← 2 is better', L, 'start', 15], [COL.three, '3 is better →', W - R, 'end', -15]].forEach(([c, t, tx, anchor, off]) => {
      svg('rect', { x: anchor === 'start' ? tx : tx - 10, y: 5, width: 10, height: 10, rx: 2, fill: c }, s);
      label(s, tx + off, 14, t, { 'text-anchor': anchor, fill: COL.ink, 'font-weight': 700, 'font-size': 13 });
    });
    rows.forEach(({ m, r }, i) => {
      const y = T + i * rowH, mid = y + rowH / 2;
      label(s, L - 10, mid + 4, marginLab(m), { 'text-anchor': 'end', fill: COL.ink, 'font-weight': 700, 'font-size': 13 });
      if (!r) { label(s, cx, mid + 4, 'no reliable edge', { 'text-anchor': 'middle', fill: COL.muted, 'font-style': 'italic' }); return; }
      const [better, e, lo, hi] = edgeOf(r), net = r[2];
      svg('path', { d: barPath(x(0), x(net), mid - barH / 2, barH), fill: shotCol(better) }, s);
      svg('line', { x1: x(r[3]), x2: x(r[4]), y1: mid, y2: mid, stroke: '#3d3d3d', 'stroke-width': 1.2 }, s);
      for (const v of [r[3], r[4]]) svg('line', { x1: x(v), x2: x(v), y1: mid - 5, y2: mid + 5, stroke: '#3d3d3d', 'stroke-width': 1.2 }, s);
      const tx = net > 0 ? x(r[4]) + 6 : x(r[3]) - 6;
      label(s, tx, mid + 4, narrow ? `+${pts(e)}` : `+${pct(e)} at ${r[1] === 0 ? 'buzzer' : clock(r[1])}`,
        { 'text-anchor': net > 0 ? 'start' : 'end', fill: COL.ink, 'font-size': 12.5 });
      const hit = svg('rect', { x: 0, y, width: W, height: rowH, fill: 'transparent', style: 'cursor:pointer', tabindex: 0, role: 'button',
        'aria-label': `${marginLab(m)}: a ${better} adds up to ${pct(e)} at ${whenLab(r[1])}. Open in the explorer.` }, s);
      const lines = [{ text: marginLab(m), cls: 'dim' }, { text: `A ${better} adds +${pct(e)}`, cls: 'strong', key: shotCol(better) },
        { text: `at ${whenLab(r[1])} · 90%: ${pts(lo)} to ${pts(hi)}` }, { text: 'Click to open in the explorer', cls: 'dim' }];
      hit.addEventListener('pointermove', ev => tip.show(ev.clientX, ev.clientY, lines));
      hit.addEventListener('pointerleave', tip.hide);
      const open = () => { tip.hide(); spot.set(m, r[1]); $('#explorer').scrollIntoView({ behavior: 'smooth', block: 'start' }); };
      hit.addEventListener('click', open);
      hit.addEventListener('keydown', ev => { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); open(); } });
    });
  });
}


//#### what teams shoot ####

function shotMix(spot, counts) {
  const fig = $('#shot-mix'), node = fig.querySelector('.chart');
  const WORDS = ['', 'one', 'two', 'three', 'four', 'five', 'six', 'seven', 'eight', 'nine', 'ten'];
  const marginWords = m => m < 0 ? `Down ${WORDS[-m]}` : m === 0 ? 'Tied' : `Up ${WORDS[m]}`;
  const sel = $('#mix-margin'), from = $('#mix-from'), to = $('#mix-to');
  const byKey = new Map(counts.map(r => [r[0] * 1000 + r[1], r]));
  for (let m = 10; m >= -10; m--) sel.append(html('option', { value: m, textContent: marginLab(m) }));
  const st = { m: -3, from: 51, to: 0 };

  function tally(m, inWindow) {
    let twos = 0, threes = 0;
    for (let sec = 0; sec <= 180; sec++) {
      const r = byKey.get(m * 1000 + sec);
      if (r && inWindow(sec)) { twos += r[2]; threes += r[3]; }
    }
    return { twos, threes, n: twos + threes };
  }
  let res;
  function update() {
    sel.value = st.m;
    //sliders run left to right like the charts: 3:00 on the left
    from.value = 180 - st.from; to.value = 180 - st.to;
    from.nextElementSibling.textContent = clock(st.from);
    to.nextElementSibling.textContent = clock(st.to);
    from.setAttribute('aria-valuetext', `${clock(st.from)} left`);
    to.setAttribute('aria-valuetext', `${clock(st.to)} left`);
    const inside = sec => sec <= st.from && sec >= st.to;
    const w = tally(st.m, inside), rest = tally(st.m, sec => !inside(sec));
    res = { ...w, restShare: rest.n ? rest.threes / rest.n : null };
    const when = st.to === 0 ? `in the last ${st.from < 60 ? `${st.from} seconds` : clock(st.from)}` : `from ${clock(st.from)} to ${clock(st.to)} left`;
    fig.querySelector('[data-k="title"]').textContent = `${marginWords(st.m)} ${when}`;
    fig.querySelector('[data-k="caption"]').textContent = `${fmt(w.n)} NBA shots, 2016–2026.`;
    draw();
  }
  const draw = responsive(node, W => {
    if (!res) return;
    const T = 22, barH = 30, H = T + barH + 30;
    const s = newSvg(node, W, H, 'Share of threes and twos in the chosen window');
    const x = v => v * W;
    if (!res.n) { label(s, 0, T + 20, 'No shots in this window', { fill: COL.muted }); return; }
    const sh3 = res.threes / res.n;
    const segs = [['3', 0, sh3, res.threes, 'three'], ['2', sh3, 1, res.twos, 'two']];
    segs.forEach(([k, a, b, n, word]) => {
      if (b - a <= 0) return;
      const first = a === 0, x0 = x(a) + (first ? 0 : 1), x1 = x(b) - (first && b < 1 ? 1 : 0);
      const seg = svg('rect', { x: x0, y: T, width: Math.max(0, x1 - x0), height: barH, rx: 4, fill: shotCol(k) }, s);
      //label under each end of the bar: "Attempted a three 63%"
      const lx = k === '3' ? 0 : W, anchor = k === '3' ? 'start' : 'end';
      const t = label(s, k === '3' ? 16 : W - 16, T + barH + 22, '', { 'text-anchor': anchor, fill: COL.ink, 'font-size': 14 });
      t.append(`Attempted a ${word} `);
      svg('tspan', { 'font-weight': 700 }, t).textContent = pct(b - a, 0);
      svg('rect', { x: k === '3' ? lx : lx - 11, y: T + barH + 12, width: 11, height: 11, rx: 2, fill: shotCol(k) }, s);
      const lines = [{ text: `${marginLab(st.m)}, ${clock(st.from)}–${clock(st.to)} left`, cls: 'dim' },
        { text: `Attempted a ${word}: ${pct(b - a)}`, cls: 'strong', key: shotCol(k) }, { text: `${fmt(n)} of ${fmt(res.n)} shots` }];
      seg.addEventListener('pointermove', e => tip.show(e.clientX, e.clientY, lines));
      seg.addEventListener('pointerleave', tip.hide);
    });
    if (res.restShare != null) {
      const bx = clamp(x(res.restShare), 1, W - 1);
      svg('line', { x1: bx, x2: bx, y1: T - 6, y2: T + barH + 6, stroke: COL.ink, 'stroke-width': 1.5, 'stroke-dasharray': '3 2' }, s);
      label(s, bx, T - 10, `Rest of the last 3 min: ${pct(res.restShare, 0)} threes`,
        { 'text-anchor': res.restShare > .6 ? 'end' : res.restShare < .4 ? 'start' : 'middle', fill: COL.ink2, 'font-size': 12 });
    }
  });
  sel.addEventListener('change', () => { st.m = +sel.value; update(); });
  from.addEventListener('input', () => { st.from = 180 - from.value; if (st.from < st.to) st.to = st.from; update(); });
  to.addEventListener('input', () => { st.to = 180 - to.value; if (st.to > st.from) st.from = st.to; update(); });
  update();
  return {
    set(m, a, b) { Object.assign(st, { m, from: a, to: b }); update(); fig.scrollIntoView({ behavior: 'smooth', block: 'start' }); }
  };
}

function zoneChart(zones, mix) {
  const fig = $('#zones'), node = fig.querySelector('.chart');
  //[margin, zone, from, to, shots, share of 3s, share of 3s elsewhere]
  const rows = zones.map(([m, zone, a, b, n, sh3, out]) => ({ m, zone, a, b, n, sh3, out })).sort((p, q) => q.m - p.m);
  const win = r => r.b === 0 ? `last ${clock(r.a)}` : `${clock(r.a)}–${clock(r.b)}`;
  fig.querySelector('tbody').replaceChildren(...rows.map(r => html('tr', {},
    html('td', { textContent: marginLab(r.m) }), html('td', { textContent: `A ${r.zone}` }), html('td', { textContent: win(r) }),
    html('td', { textContent: fmt(r.n) }), html('td', { textContent: pct(r.sh3, 0) }), html('td', { textContent: pct(r.out, 0) }))));

  responsive(node, W => {
    const L = W < 560 ? 104 : 150, R = 6, rowH = 42, barH = 24, headH = 30, gap = 14;
    const groups = ['2', '3'].map(z => rows.filter(r => r.zone === z));
    const H = groups.reduce((t, g) => t + headH + g.length * rowH, 0) + gap + 24;
    const pw = W - L - R, x = v => L + v * pw;
    const s = newSvg(node, W, H, 'Share of threes and twos teams took where the model prefers each shot');
    let y = 0;
    for (const t of [0, .25, .5, .75, 1]) label(s, x(t), H - 6, pct(t, 0), { 'text-anchor': t ? t === 1 ? 'end' : 'middle' : 'start', fill: COL.muted });
    groups.forEach((g, gi) => {
      const z = gi ? '3' : '2';
      svg('rect', { x: 0, y: y + 9, width: 11, height: 11, rx: 2, fill: shotCol(z) }, s);
      label(s, 17, y + 19, `Where the model says shoot a ${z}`, { fill: COL.ink, 'font-weight': 700, 'font-size': 14 });
      y += headH;
      g.forEach(r => {
        const by = y + (rowH - barH) / 2;
        label(s, 0, by + 10, marginLab(r.m), { fill: COL.ink, 'font-weight': 700, 'font-size': 13 });
        label(s, 0, by + 25, `${win(r)} · ${fmt(r.n)}`, { fill: COL.muted, 'font-size': 11.5 });
        [['3', 0, r.sh3, r.zone === '2'], ['2', r.sh3, 1, r.zone === '3']].forEach(([k, a, b, bad]) => {
          const fill = bad ? shotCol(k) : tint(shotCol(k), .62);
          const x0 = x(a) + (a ? 1 : 0), x1 = x(b) - (a ? 0 : 1);
          svg('rect', { x: x0, y: by, width: Math.max(0, x1 - x0), height: barH, rx: 3, fill }, s);
          if (x1 - x0 > 54) label(s, (x0 + x1) / 2, by + barH / 2 + 4.5, `${pct(b - a, 0)} ${k}s`,
            { 'text-anchor': 'middle', fill: onFill(fill), 'font-weight': bad ? 700 : 400, 'font-size': 12.5, 'pointer-events': 'none' });
        });
        svg('line', { x1: x(r.out), x2: x(r.out), y1: by - 4, y2: by + barH + 4, stroke: COL.ink, 'stroke-width': 1.5, 'stroke-dasharray': '3 2', 'pointer-events': 'none' }, s);
        const hit = svg('rect', { x: 0, y, width: W, height: rowH, fill: 'transparent', style: 'cursor:pointer', tabindex: 0, role: 'button',
          'aria-label': `${marginLab(r.m)}, ${win(r)}: ${pct(r.sh3, 0)} threes over ${fmt(r.n)} shots. Load in the chart above.` }, s);
        const lines = [{ text: `${marginLab(r.m)} · ${win(r)} left`, cls: 'dim' },
          { text: `${pct(r.sh3, 0)} threes, ${pct(1 - r.sh3, 0)} twos`, cls: 'strong', key: shotCol(r.zone) },
          { text: `${fmt(r.n)} shots · model says a ${r.zone}` },
          { text: `Elsewhere in the last 3 min: ${pct(r.out, 0)} threes`, cls: 'dim' }];
        hit.addEventListener('pointermove', e => tip.show(e.clientX, e.clientY, lines));
        hit.addEventListener('pointerleave', tip.hide);
        const open = () => { tip.hide(); mix.set(r.m, r.a, r.b); };
        hit.addEventListener('click', open);
        hit.addEventListener('keydown', e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); open(); } });
        y += rowH;
      });
      y += gap;
    });
  });
}

})();
