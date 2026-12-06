//a full court with ten moving players, for Make the Call (index.html) and the article's possession demo.
//the motion is illustrative: nbasim gives each play's outcome, clock and score, not player positions.
//
//  const c = Court.mount(svgElement)
//  c.setup(1)                     your team set up on offense (1) or the opponent's (2)
//  c.preview('two' | 'three' | '')  highlight the paint or the arc on your end
//  c.play(ev, i, ms, done)        animate play i of an nbasim run (ev = run.ev); ms 0 jumps to the end
//  c.final(won)                   "FINAL \u00b7 WIN" / "FINAL \u00b7 LOSS"
//  c.stop()
(function (root) {
  'use strict';
  const NS = 'http://www.w3.org/2000/svg';
  const W = 600, H = 300, RIM = [549, 150];
  //your team attacks the right hoop; the opponent's spots are the same, turned 180 degrees
  const OFF = [[412, 150], [478, 66], [478, 234], [556, 34], [556, 266]];
  const DEF = [[436, 150], [498, 84], [498, 216], [538, 54], [538, 246]];
  const FT_O = [[468, 150], [512, 112], [512, 188], [414, 82], [414, 218]];
  const FT_D = [[400, 150], [530, 112], [530, 188], [440, 104], [440, 196]];

  const clamp = f => Math.max(0, Math.min(1, f));
  const ease = f => f * f * (3 - 2 * f);
  const lerp = (a, b, f) => [a[0] + (b[0] - a[0]) * f, a[1] + (b[1] - a[1]) * f];
  const flip = p => [W - p[0], H - p[1]];
  const hand = p => [p[0] + 7, p[1] + 6];
  const set = (arr, ch) => arr.map((p, j) => ch[j] || p);
  const reduced = () => root.matchMedia && root.matchMedia('(prefers-reduced-motion: reduce)').matches;
  function el(tag, attrs, parent) {
    const e = document.createElementNS(NS, tag);
    for (const k in attrs) e.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(e);
    return e;
  }

  //static court: floor, your scoring zones (hidden until previewed), lines, hoops, then the moving layers
  const COURT = `
    <rect class="ct-floor" x="0" y="0" width="${W}" height="${H}" rx="10"/>
    <rect class="ct-paint" x="20" y="96" width="96" height="108"/>
    <rect class="ct-paint" x="484" y="96" width="96" height="108"/>
    <g class="ct-zone ct-zone-2"><rect x="484" y="96" width="96" height="108"/></g>
    <g class="ct-zone ct-zone-3"><path d="M580 34 H494 A124 124 0 0 0 494 266 H580"/></g>
    <g class="ct-lines">
      <rect x="20" y="16" width="560" height="268"/>
      <path d="M300 16V284 M20 96H116V204H20 M580 96H484V204H580"/>
      <path d="M20 34 H106 A124 124 0 0 1 106 266 H20 M580 34 H494 A124 124 0 0 0 494 266 H580"/>
      <path d="M116 116 A34 34 0 0 1 116 184 M484 116 A34 34 0 0 0 484 184"/>
      <circle cx="300" cy="150" r="34"/>
    </g>
    <g class="ct-hoops">
      <path d="M40 134V166 M560 134V166"/>
      <circle cx="51" cy="150" r="7"/><circle cx="549" cy="150" r="7"/>
      <circle class="ct-wave" data-wave="1" cx="549" cy="150" r="7"/>
      <circle class="ct-wave" data-wave="2" cx="51" cy="150" r="7"/>
    </g>
    <path class="ct-trail" d="" pathLength="1"/>
    <ellipse class="ct-shadow" rx="5" ry="2.4"/>
    <g class="ct-players"></g>
    <g class="ct-ball"><circle r="5.2"/><path d="M-5 0H5 M0 -5Q3 0 0 5"/></g>
    <g class="ct-callout"><rect y="-12" height="24" rx="12"/><text y="4.5"></text></g>`;

  //styles travel with the script so the game and the article share them. colors come from the page's
  //own tokens (--ink, --two, ...) with the same values as fallbacks
  const CSS = `
    .court { display: block; width: 100%; height: auto; overflow: visible; }
    .ct-floor { fill: var(--panel, #f6f6f4); }
    .ct-paint { fill: #ecece7; }
    .ct-lines { fill: none; stroke: #cfcfc8; stroke-width: 1.5; }
    .ct-hoops path { stroke: var(--ink, #1f1f1f); stroke-width: 2.5; stroke-linecap: round; }
    .ct-hoops circle { fill: none; stroke: var(--muted, #6e6e6e); stroke-width: 2; }
    .ct-zone { opacity: 0; transition: opacity .2s; }
    .ct-zone-2 rect { fill: var(--two, #ff7f0e); fill-opacity: .2; stroke: var(--two, #ff7f0e); stroke-width: 2; }
    .ct-zone-3 path { fill: none; stroke: var(--three, #1f77b4); stroke-width: 12; stroke-opacity: .22; }
    .court[data-preview="two"] .ct-zone-2, .court[data-preview="three"] .ct-zone-3 { opacity: 1; }
    .ct-trail { fill: none; stroke-width: 2; stroke-dasharray: 1; stroke-dashoffset: 1; opacity: 0; stroke-linecap: round; }
    .ct-trail.on { opacity: .9; }
    .ct-trail.ct-shot2 { stroke: var(--two, #ff7f0e); }
    .ct-trail.ct-shot3 { stroke: var(--three, #1f77b4); }
    .ct-shadow { fill: var(--ink, #1f1f1f); }
    .ct-ball circle { fill: #e9a53c; stroke: #7a4f12; stroke-width: 1; }
    .ct-ball path { fill: none; stroke: #7a4f12; stroke-width: .8; opacity: .7; }
    .ct-tok text { font: 700 10px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif; text-anchor: middle; }
    .ct-you .ct-disc { fill: var(--ink, #1f1f1f); }
    .ct-you text { fill: #fff; }
    .ct-opp .ct-disc { fill: #fff; stroke: var(--ink, #1f1f1f); stroke-width: 1.6; }
    .ct-opp text { fill: var(--ink, #1f1f1f); }
    .ct-halo { fill: none; stroke: var(--ink, #1f1f1f); stroke-width: 1.2; stroke-dasharray: 2.5 2.5; opacity: 0; }
    .ct-tok.has-ball .ct-halo { opacity: .55; }
    .ct-wave { fill: none; stroke-width: 2; opacity: 0; transform-box: fill-box; transform-origin: center; }
    .ct-wave.make { stroke: var(--win, #2e7d32); animation: ct-wave .7s ease-out; }
    .ct-wave.miss { stroke: var(--muted, #6e6e6e); animation: ct-wave .5s ease-out; }
    @keyframes ct-wave { from { opacity: .9; transform: scale(1); } to { opacity: 0; transform: scale(3.2); } }
    .ct-callout { opacity: 0; transition: opacity .15s; pointer-events: none; }
    .ct-callout.on { opacity: 1; }
    .ct-callout text { font: 700 12px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif; text-anchor: middle; letter-spacing: .04em; }
    .ct-neutral rect { fill: #fff; stroke: var(--hair, #e4e4e0); } .ct-neutral text { fill: var(--ink, #1f1f1f); }
    .ct-ink rect { fill: var(--ink, #1f1f1f); } .ct-ink text { fill: #fff; }
    .ct-two rect { fill: var(--two, #ff7f0e); } .ct-two text { fill: var(--ink, #1f1f1f); }
    .ct-three rect { fill: var(--three, #1f77b4); } .ct-three text { fill: #fff; }
    .ct-win rect { fill: var(--win, #2e7d32); } .ct-win text { fill: #fff; }
    .ct-loss rect { fill: var(--loss, #b3261e); } .ct-loss text { fill: #fff; }
    @media (prefers-reduced-motion: reduce) { .ct-wave.make, .ct-wave.miss { animation: none; } }`;
  let styled = false;

  function mount(svg) {
    if (!styled) { styled = true; document.head.appendChild(Object.assign(document.createElement('style'), { textContent: CSS })); }
    svg.classList.add('court');
    svg.setAttribute('viewBox', `0 0 ${W} ${H}`);
    svg.innerHTML = COURT;
    const q = s => svg.querySelector(s);
    const layer = q('.ct-players'), ballG = q('.ct-ball'), shadow = q('.ct-shadow'), trail = q('.ct-trail');
    const call = q('.ct-callout'), callRect = call.querySelector('rect'), callText = call.querySelector('text');
    const token = (team, n) => {
      const g = el('g', { class: `ct-tok ct-${team}` }, layer);
      el('circle', { class: 'ct-halo', r: 13.5 }, g);
      el('circle', { class: 'ct-disc', r: 9.5 }, g);
      el('text', { y: 3.6 }, g).textContent = n;
      return g;
    };
    const teams = { you: [1, 2, 3, 4, 5].map(n => token('you', n)), opp: [1, 2, 3, 4, 5].map(n => token('opp', n)) };
    let state = null, raf = 0, keys = null, held = '';
    //the play in flight: its end state, and the timer that finishes it if the browser stops sending
    //frames (background tab, throttled iframe)
    let pendingEnd = null, fallback = 0;

    //one moment of a play, in attacking-right coordinates, as screen positions for both teams
    //ball: { who: 'O' | 'D', j } (held) or { at: [x, y] } (loose)
    function frame(side, O, D, ball) {
      const or = side === 1 ? p => p : flip;
      const Os = O.map(or), Ds = D.map(or);
      const s = { you: side === 1 ? Os : Ds, opp: side === 1 ? Ds : Os };
      if (ball.who) {
        s.carrier = [(ball.who === 'O') === (side === 1) ? 'you' : 'opp', ball.j];
        s.ball = hand(s[s.carrier[0]][ball.j]);
      } else { s.carrier = null; s.ball = or(ball.at); }
      return s;
    }

    function paint(s, ball, z, carrier) {
      for (const t of ['you', 'opp']) teams[t].forEach((g, k) => {
        g.setAttribute('transform', `translate(${s[t][k][0].toFixed(1)},${s[t][k][1].toFixed(1)})`);
      });
      //carrier ring and stacking change only when the ball changes hands
      const who = carrier ? carrier.join() : '';
      if (who !== held) {
        held = who;
        for (const t of ['you', 'opp']) teams[t].forEach((g, k) => g.classList.toggle('has-ball', !!carrier && carrier[0] === t && carrier[1] === k));
        if (carrier) layer.appendChild(teams[carrier[0]][carrier[1]]);
      }
      ballG.setAttribute('transform', `translate(${ball[0].toFixed(1)},${(ball[1] - z).toFixed(1)}) scale(${(1 + z / 140).toFixed(3)})`);
      shadow.setAttribute('cx', ball[0].toFixed(1));
      shadow.setAttribute('cy', (ball[1] + 4).toFixed(1));
      shadow.setAttribute('opacity', Math.max(0.08, 0.3 - z * 0.004).toFixed(2));
    }

    function say(text, tone, at) {
      if (!text) { call.classList.remove('on'); return; }
      const w = Math.max(44, text.length * 7.4 + 22);
      const x = Math.max(w / 2 + 8, Math.min(W - w / 2 - 8, at[0])), y = Math.max(20, Math.min(H - 20, at[1]));
      callRect.setAttribute('x', -w / 2); callRect.setAttribute('width', w);
      callText.textContent = text;
      call.setAttribute('class', `ct-callout on ct-${tone}`);
      call.setAttribute('transform', `translate(${x.toFixed(1)},${y.toFixed(1)})`);
    }
    function wave(side, kind) {
      const w = q(`[data-wave="${side}"]`);
      w.classList.remove('make', 'miss');
      void w.getBoundingClientRect();
      w.classList.add(kind);
    }

    //the keyframes for play i
    function plan(ev, i) {
      const e = ev.e[i], side = ev.o[i] === 2 ? 2 : 1, or = side === 1 ? p => p : flip;
      const flank = i % 2 ? 1 : -1, at = (x, dy) => [x, 150 + flank * dy];
      const out = { side, keys: [], says: [] };
      const key = (t, O, D, ball, o = {}) => out.keys.push({ t, s: frame(side, O, D, ball), ...o });
      const sayAt = (t, text, tone, p) => out.says.push({ t, text, tone, at: or(p) });
      if (ev.to?.[i]) sayAt(0, 'TIMEOUT', 'neutral', [300, 150]);
      if (e === 'end_period') {
        const last = i === ev.e.length - 1;
        sayAt(0, last ? 'FINAL' : 'OVERTIME', 'ink', side === 1 ? [300, 150] : flip([300, 150]));
        return out;
      }
      const turned = i > 0 && ev.o[i - 1] !== ev.o[i];
      let O = OFF, D = DEF;
      key(turned ? .34 : .22, O, D, { who: 'O', j: 0 });

      const three = /^fg3|shoot3$/.test(e), shot = e.startsWith('fg'), make = /_make$|_and1$/.test(e);
      const rebound = (t, pos) => {
        const k = i % 2 ? 4 : 3;
        if (ev.r[i] === 'o') { O = set(O, { [k]: at(526, 30) }); key(t, O, D, { who: 'O', j: k }, { loft: 14 }); }
        else { D = set(D, { [k]: at(532, 26) }); key(t, O, D, { who: 'D', j: k }, { loft: 14 }); }
        return pos;
      };
      if (e === 'turnover') {
        O = set(O, { 0: at(450, 30) }); D = set(D, { 0: at(464, 22) });
        key(.62, O, D, { who: 'O', j: 0 });
        D = set(D, { 0: at(428, 34) });
        key(1, O, D, { who: 'D', j: 0 });
        sayAt(.7, 'TURNOVER', 'neutral', at(450, 64));
      } else if (shot) {
        let j = 0;
        if (three) {
          j = [1, 3, 2, 4][i % 4];
          D = set(D, { [j]: lerp(D[j], O[j], .55) });
          key(.5, O, D, { who: 'O', j }, { loft: 6 });
        } else {
          O = set(O, { 0: at(516, 14) }); D = set(D, { 0: at(532, 6) });
          key(.56, O, D, { who: 'O', j: 0 });
        }
        const land = make ? RIM : at(538, 20);
        key(.82, O, D, { at: land }, { loft: three ? 58 : 34, shot: three ? 3 : 2, rim: make ? 'make' : 'miss' });
        if (!make && ev.r[i]) rebound(1);
        else key(1, O, D, { at: make ? [RIM[0] - 3, RIM[1] + 12] : land });
        const pts = three ? 3 : 2;
        if (make) sayAt(.84, e.endsWith('_and1') ? `+${pts} AND-1` : `+${pts}`, three ? 'three' : 'two', [508, 100]);
        else sayAt(.84, ev.r[i] === 'o' ? 'MISS \u00b7 OFF. REBOUND' : 'MISS', 'neutral', [508, 100]);
      } else if (e.startsWith('foul') && ev.fta[i] > 0) {
        O = FT_O; D = FT_D;
        key(.46, O, D, { who: 'O', j: 0 });
        const made = ev.ftm[i] === ev.fta[i] || (ev.ftm[i] > 0 && !ev.r[i]);
        key(.76, O, D, { at: made ? RIM : at(538, 10) }, { loft: 30, rim: made ? 'make' : 'miss' });
        if (!made && ev.r[i]) rebound(1);
        else key(1, O, D, { at: made ? [RIM[0] - 3, RIM[1] + 12] : at(538, 10) });
        sayAt(.3, `FOUL \u00b7 ${ev.ftm[i]} OF ${ev.fta[i]} FT`, 'neutral', [470, 100]);
      } else if (e.startsWith('foul')) {
        O = set(O, { 0: at(444, 18) }); D = set(D, { 0: at(456, 10) });
        key(.7, O, D, { who: 'O', j: 0 });
        key(1, O, D, { who: 'O', j: 0 });
        sayAt(.6, 'FOUL', 'neutral', at(450, 52));
      } else key(1, O, D, { who: 'O', j: 0 });
      return out;
    }

    //stop the play in flight without its callback. its players keep their end positions, so the
    //next play starts from where this one was headed
    function stop() {
      cancelAnimationFrame(raf); raf = 0;
      clearTimeout(fallback); fallback = 0;
      if (pendingEnd) { state = pendingEnd; pendingEnd = null; }
    }
    function setup(side = 1) {
      stop();
      trail.classList.remove('on');
      say('');
      state = frame(side, OFF, DEF, { who: 'O', j: 0 });
      paint(state, state.ball, 0, state.carrier);
    }
    function preview(shot) { svg.dataset.preview = shot || ''; }

    function play(ev, i, ms, done) {
      stop();
      preview('');
      trail.classList.remove('on');
      const p = plan(ev, i);
      if (!state) setup(p.side);
      keys = [{ t: 0, s: state }, ...p.keys];
      let said = -1, waved = false, seg = 0, over = false;
      pendingEnd = keys[keys.length - 1].s;
      const end = () => {
        if (over) return;
        over = true;
        cancelAnimationFrame(raf); clearTimeout(fallback);
        raf = 0; fallback = 0; pendingEnd = null;
        const last = keys[keys.length - 1];
        state = last.s;
        paint(state, state.ball, 0, state.carrier);
        const shotKey = keys.find(k => k.rim);
        if (shotKey && !waved) wave(p.side, shotKey.rim);
        const s = p.says[p.says.length - 1];
        say(s ? s.text : '', s?.tone, s?.at || [0, 0]);
        if (done) done();
      };
      if (!ms || reduced() || keys.length < 2) { end(); return; }
      const t0 = performance.now();
      fallback = setTimeout(end, ms + 400);
      const tick = now => {
        const f = clamp((now - t0) / ms);
        if (f >= 1) { end(); return; }
        let k = 1;
        while (k < keys.length - 1 && keys[k].t < f) k++;
        const a = keys[k - 1], b = keys[k], g = clamp((f - a.t) / Math.max(0.001, b.t - a.t)), eg = ease(g);
        if (k !== seg) {
          //a shot just finished: hit the rim
          if (seg && keys[seg].rim && !waved) { waved = true; wave(p.side, keys[seg].rim); }
          seg = k;
          if (b.shot) {
            const p0 = a.s.ball, p2 = b.s.ball, cx = (p0[0] + p2[0]) / 2, cy = (p0[1] + p2[1]) / 2 - 2 * b.loft;
            trail.setAttribute('d', `M${p0[0].toFixed(1)} ${p0[1].toFixed(1)}Q${cx.toFixed(1)} ${cy.toFixed(1)} ${p2[0].toFixed(1)} ${p2[1].toFixed(1)}`);
            trail.setAttribute('class', `ct-trail on ct-shot${b.shot}`);
          }
        }
        if (b.shot) trail.style.strokeDashoffset = (1 - g).toFixed(3);
        const s = { you: a.s.you.map((v, j) => lerp(v, b.s.you[j], eg)), opp: a.s.opp.map((v, j) => lerp(v, b.s.opp[j], eg)) };
        const held = a.s.carrier && b.s.carrier && a.s.carrier[0] === b.s.carrier[0] && a.s.carrier[1] === b.s.carrier[1];
        let ball, z = 0;
        if (held) ball = hand(s[b.s.carrier[0]][b.s.carrier[1]]);
        else { ball = lerp(a.s.ball, b.s.ball, b.loft ? g : eg); z = (b.loft || 0) * 4 * g * (1 - g); }
        paint(s, ball, z, held ? b.s.carrier : null);
        for (let n = said + 1; n < p.says.length && p.says[n].t <= f; n++) { said = n; say(p.says[n].text, p.says[n].tone, p.says[n].at); }
        raf = requestAnimationFrame(tick);
      };
      raf = requestAnimationFrame(tick);
    }

    function final(won) { say(won ? 'FINAL \u00b7 WIN' : 'FINAL \u00b7 LOSS', won ? 'win' : 'loss', [300, 150]); }

    setup(1);
    return { setup, preview, play, final, stop };
  }

  root.Court = { mount };
})(window);
