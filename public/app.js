// cs135 drill — app logic
(function () {
  const { Editor, highlight, esc } = window.RKT;
  const { md, code } = window.MD;
  const $ = (s) => document.querySelector(s);

  const LECTURES = ['Racket for Python people', 'Values & expressions', 'Functions', 'Conditionals', 'Recursion',
    'Lists', 'Recursion on lists', 'Producing lists', 'Efficiency', 'Multiple arguments', 'Accumulative recursion',
    'Lists of lists', 'Strings', 'Binary trees', 'General recursion', 'General trees', 'Local', 'Lambda',
    'First-class functions', 'Functional abstraction', 'Directed graphs', 'Randomness', 'History', 'Complete'];
  const TYPES = ['code', 'predict', 'step', 'mcq', 'text', 'gen'];
  const pad = (n) => String(n).padStart(2, '0');

  const S = {
    bank: [], byId: {}, notes: {},
    prog: { attempts: {}, drafts: {}, settings: { from: 1, to: 23, types: TYPES.slice() } },
    cur: null, recent: [], passedNow: false, mode: 'drill', ed: null, noteSel: 0, busy: false,
  };

  // ---------- persistence ----------
  let saveT = null;
  function save() {
    clearTimeout(saveT);
    saveT = setTimeout(() => fetch('/api/state', { method: 'POST', body: JSON.stringify(S.prog) }), 600);
  }
  function att(id) { return S.prog.attempts[id] || (S.prog.attempts[id] = { n: 0, ok: 0, last: null }); }
  function record(id, pass) {
    const a = att(id);
    a.n++; if (pass) a.ok++; a.last = pass ? 'pass' : 'fail'; a.t = Date.now();
    save(); stat();
  }

  // ---------- pool & picking ----------
  function inRange(q) {
    const { from, to } = S.prog.settings;
    return q.lecture >= from && q.lecture <= to;
  }
  function pool() {
    const t = S.prog.settings.types;
    return S.bank.filter((q) => inRange(q) && t.includes(q.type));
  }
  function gens() {
    if (!S.prog.settings.types.includes('gen')) return [];
    const { from, to } = S.prog.settings;
    return (window.GEN || []).filter((g) => g.lecture >= from && g.lecture <= to);
  }
  function weight(q) {
    const a = S.prog.attempts[q.id];
    if (S.recent.includes(q.id)) return 0;
    if (!a || a.n === 0) return 4;
    if (a.last === 'fail') return 7;
    return 0.6 / (a.ok * a.ok);
  }
  function pickNext() {
    const P = pool();
    const G = gens();
    const useGen = G.length && (P.length === 0 || Math.random() < (P.length < 30 ? 0.5 : 0.22));
    if (useGen) {
      const g = G[Math.floor(Math.random() * G.length)];
      try { return g.make(); } catch (e) { console.error(e); }
    }
    if (!P.length) return null;
    let total = 0;
    const ws = P.map((q) => { const w = weight(q); total += w; return w; });
    if (total === 0) return P[Math.floor(Math.random() * P.length)];
    let r = Math.random() * total;
    for (let i = 0; i < P.length; i++) { r -= ws[i]; if (r <= 0) return P[i]; }
    return P[P.length - 1];
  }

  // ---------- top bar ----------
  function stat() {
    const P = S.bank.filter(inRange);
    const solved = P.filter((q) => (S.prog.attempts[q.id] || {}).last === 'pass').length;
    const tried = P.filter((q) => S.prog.attempts[q.id]).length;
    $('#stat').textContent = `${solved} / ${P.length} solved · ${tried - solved} to redo`;
  }
  function buildBar() {
    const opts = LECTURES.map((t, i) => (i === 0 ? '' : `<option value="${i}">${pad(i)}</option>`)).join('');
    $('#from').innerHTML = opts; $('#to').innerHTML = opts;
    $('#from').value = S.prog.settings.from; $('#to').value = S.prog.settings.to;
    $('#from').title = 'from lecture'; $('#to').title = 'through lecture (cumulative)';
    const onRange = (which) => () => {
      let f = +$('#from').value, t = +$('#to').value;
      if (f > t) { if (which === 'from') t = f; else f = t; }
      S.prog.settings.from = f; S.prog.settings.to = t;
      $('#from').value = f; $('#to').value = t;
      save(); stat(); next();
    };
    $('#from').onchange = onRange('from'); $('#to').onchange = onRange('to');
    $('#types').innerHTML = TYPES.map((t) => `<button data-t="${t}">${t}</button>`).join('');
    $('#types').querySelectorAll('button').forEach((b) => {
      const sync = () => b.classList.toggle('on', S.prog.settings.types.includes(b.dataset.t));
      sync();
      b.onclick = () => {
        const ts = S.prog.settings.types;
        const t = b.dataset.t;
        if (ts.includes(t)) { if (ts.length > 1) ts.splice(ts.indexOf(t), 1); } else ts.push(t);
        sync(); save(); stat(); next();
      };
    });
    document.querySelectorAll('#bar .tab').forEach((b) => { b.onclick = () => setMode(b.dataset.mode); });
  }

  function setMode(m, lec) {
    S.mode = m;
    document.querySelectorAll('#bar .tab').forEach((b) => b.classList.toggle('on', b.dataset.mode === m));
    const drill = m === 'drill';
    ['#left', '#right'].forEach((s) => $(s).classList.toggle('hidden', !drill));
    ['#notesnav', '#notesbody'].forEach((s) => $(s).classList.toggle('hidden', drill));
    if (!drill) showNote(lec != null ? lec : S.noteSel);
    else if (S.ed && S.cur && !['mcq', 'text'].includes(S.cur.type)) S.ed.focus();
  }

  // ---------- notes ----------
  function buildNotesNav() {
    $('#notesnav').innerHTML = LECTURES.map((t, i) => `<div data-i="${i}">${pad(i)} ${esc(t)}</div>`).join('');
    $('#notesnav').querySelectorAll('div').forEach((d) => { d.onclick = () => showNote(+d.dataset.i); });
  }
  function showNote(i) {
    S.noteSel = i;
    $('#notesnav').querySelectorAll('div').forEach((d) => d.classList.toggle('on', +d.dataset.i === i));
    const m = S.notes['L' + pad(i)];
    $('#notesbody').innerHTML = m ? md(m) : `<h1>L${pad(i)} · ${esc(LECTURES[i])}</h1><p class="muted">No notes yet.</p>`;
    $('#notesbody').scrollTop = 0;
  }

  // ---------- rendering a question ----------
  const DIFF = ['', '●○○', '●●○', '●●●'];
  function renderLeft(q) {
    const a = S.prog.attempts[q.id];
    const status = !a ? 'new' : a.last === 'pass' ? `solved ×${a.ok}` : 'redo';
    let h = `<div class="meta"><span>L${pad(q.lecture)} ${esc(LECTURES[q.lecture] || '')}</span><span>${q.type}</span>`;
    if (q.src) h += `<span>${esc(q.src)}</span>`;
    h += `<span class="dots">${DIFF[q.diff || 1]}</span><span>${q.generated ? 'generated' : status}</span>`;
    h += `<span class="link" id="tldr">tldr</span></div>`;
    h += `<h1 class="qt">${esc(q.title || q.id)}</h1>`;
    h += `<div class="prompt md">${md(q.prompt || '')}</div>`;
    if (q.preamble) h += `<div class="label">given</div>${code(q.preamble)}`;
    if (q.type === 'predict' || q.type === 'step') {
      if (q.setup && q.setup.trim()) h += `<div class="label">definitions</div>${code(q.setup)}`;
      h += `<div class="label">${q.type === 'predict' ? 'value of' : 'evaluate'}</div>${code(q.expr)}`;
      if (q.type === 'step') h += `<p class="muted" style="font-size:15px">One step per line, each starting with <code>=&gt;</code>. Enter adds the next <code>=&gt;</code>; shift-enter for a plain newline. Finished definitions may be omitted. Error → write <code>error</code>.</p>`;
      if (q.type === 'predict') h += `<p class="muted" style="font-size:15px">Type the value (e.g. <code>(list 1 2)</code>, <code>'a</code>, <code>true</code>), or <code>error</code>.</p>`;
    }
    h += `<div class="after">${q.hint ? '<span id="hint">hint</span>' : ''}<span id="sol">solution</span><span id="skip">skip →</span></div>`;
    h += `<div class="reveal" id="reveal"></div>`;
    $('#left').innerHTML = h;
    $('#left').scrollTop = 0;
    $('#tldr').onclick = () => setMode('notes', q.lecture);
    if (q.hint) $('#hint').onclick = () => { $('#reveal').innerHTML = `<div class="md">${md('*' + q.hint + '*')}</div>`; };
    $('#sol').onclick = () => reveal(q);
    $('#skip').onclick = () => next();
  }

  function draftKey(q) { return q.generated ? null : q.id; }
  function renderRight(q) {
    $('#verdict').textContent = ''; $('#verdict').className = 'verdict';
    $('#results').innerHTML = '';
    const choice = q.type === 'mcq' || q.type === 'text';
    $('#edwrap').classList.toggle('hidden', choice);
    $('#answer').classList.toggle('hidden', !choice);
    $('#run').classList.toggle('hidden', q.type === 'mcq');
    if (q.type === 'mcq') {
      $('#answer').innerHTML = q.choices.map((c, i) => `<div class="choice" data-i="${i}"><span class="ix">${i + 1}</span><span>${MD.inline(c)}</span></div>`).join('');
      $('#answer').querySelectorAll('.choice').forEach((d) => { d.onclick = () => answerMcq(q, +d.dataset.i); });
      return;
    }
    if (q.type === 'text') {
      $('#answer').innerHTML = `<input class="textans" id="textans" placeholder="answer, then ⌘↵" autocomplete="off" spellcheck="false">`;
      const inp = $('#textans');
      inp.onkeydown = (e) => { if (e.key === 'Enter') { e.preventDefault(); run(e.metaKey || e.ctrlKey); } };
      setTimeout(() => inp.focus(), 0);
      return;
    }
    S.ed = new Editor($('#edwrap'), { onRun: () => run(true), onNext: () => next(), stepMode: q.type === 'step' });
    const k = draftKey(q);
    let init = k && S.prog.drafts[k];
    if (init == null) {
      if (q.type === 'code') init = q.starter || '';
      else if (q.type === 'step') init = `${q.expr}\n=> `;
      else init = '';
    }
    S.ed.value = init;
    S.ed.setPlaceholder(q.type === 'predict' ? 'value — or error' : q.type === 'code' ? '(define (f ...) ...)' : '');
    S.ed.onChange = (v) => { if (k) { S.prog.drafts[k] = v; save(); } };
    setTimeout(() => {
      S.ed.focus();
      const len = S.ed.value.length;
      if (q.type === 'step') S.ed.ta.setSelectionRange(len, len);
      else if (q.type === 'code') {
        const dots = S.ed.value.indexOf('...');
        if (dots >= 0) S.ed.ta.setSelectionRange(dots, dots + 3);
      }
    }, 0);
  }

  function show(q) {
    S.cur = q; S.passedNow = false; S.revealed = false;
    if (!q) {
      $('#left').innerHTML = '<div class="empty">Nothing in this range. Widen the lecture range or enable more types.</div>';
      $('#edwrap').innerHTML = ''; $('#results').innerHTML = ''; return;
    }
    if (!q.generated) { S.recent.push(q.id); if (S.recent.length > 12) S.recent.shift(); }
    renderLeft(q); renderRight(q);
  }
  function next() { if (S.mode !== 'drill') return; show(pickNext()); }

  // ---------- grading ----------
  function verdict(ok, text) {
    const v = $('#verdict');
    v.textContent = text; v.className = 'verdict ' + (ok ? 'ok' : 'bad');
  }
  async function post(spec) {
    const r = await fetch('/api/run', { method: 'POST', body: JSON.stringify(spec) });
    return r.json();
  }
  function specFor(q, codeText) {
    const s = { type: q.type, lang: q.lang || 'isl+', code: codeText };
    for (const k of ['preamble', 'tests', 'within', 'forbid', 'require', 'noRecursion', 'setup', 'expr']) if (q[k] != null) s[k] = q[k];
    return s;
  }
  function trackId(q) { return q.generated ? q.genId : q.id; }

  async function run(nextIfPassed) {
    const q = S.cur;
    if (!q || S.busy) return;
    if (S.passedNow && nextIfPassed) return next();
    if (q.type === 'text') return answerText(q);
    if (q.type === 'mcq') return;
    S.busy = true;
    verdict(true, '…'); $('#verdict').className = 'verdict muted';
    let r;
    try { r = await post(specFor(q, S.ed.value)); } catch (e) { r = { ok: false, error: 'Server not reachable. Is racket server.rkt running?' }; }
    S.busy = false;
    const res = $('#results');
    if (!r.ok) {
      verdict(false, 'error');
      res.innerHTML = `<div class="res"><span class="x">${esc(r.error || 'error')}</span></div>`;
      if (!q.generated || true) record(trackId(q), false);
      return;
    }
    let pass;
    if (q.type === 'code') {
      pass = r.passed === r.total && r.total > 0;
      verdict(pass, `${r.passed}/${r.total} tests`);
      let h = '';
      const seenErr = new Set();
      let shown = 0, hidden = 0;
      for (const t of r.results.filter((x) => !x.pass)) {
        if (t.expr === 'rule check') { h += `<div class="res"><span class="x">✗ ${esc(t.error)}</span></div>`; continue; }
        if ((t.error && seenErr.has(t.error)) || shown >= 4) { hidden++; continue; }
        if (t.error) seenErr.add(t.error);
        shown++;
        h += `<div class="res"><span class="x">✗</span> ${esc(t.expr)}\n   ${t.error ? `<span class="x">${esc(t.error)}</span>` : `got <span class="x">${esc(t.actual)}</span>`}\n   want <span class="v">${esc(t.expected)}</span></div>`;
      }
      if (hidden) h += `<div class="res d">+ ${hidden} more failing</div>`;
      const okCount = r.results.filter((x) => x.pass).length;
      if (okCount) h += `<div class="res d"><span class="v">✓</span> ${r.results.filter((x) => x.pass).map((x) => esc(x.expr)).join('   ')}</div>`;
      if (r.output && r.output.trim()) h += `<div class="res-h">your output</div><div class="res d">${esc(r.output)}</div>`;
      res.innerHTML = h;
    } else if (q.type === 'predict') {
      pass = r.pass;
      verdict(pass, pass ? 'correct' : 'wrong');
      res.innerHTML = `<div class="res">${pass ? '' : `you <span class="x">${esc(r.actual)}</span>\n`}answer <span class="v">${esc(r.expected)}</span></div>`;
    } else if (q.type === 'step') {
      pass = r.pass;
      verdict(pass, `${r.passed}/${r.total} steps`);
      let h = '';
      if (!pass && r.firstWrong) {
        const fw = r.firstWrong;
        h += `<div class="res">step ${fw.index}\n   got  <span class="x">${esc(fw.got)}</span>\n   want <span class="v">${esc(fw.expected)}</span></div>`;
      }
      if (pass) h += `<div class="res d">${esc(r.steps.slice(1).map((s) => '=> ' + s.replace(/\n/g, '\n   ')).join('\n'))}</div>`;
      res.innerHTML = h;
    }
    if (pass) S.passedNow = true;
    if (!S.revealed) record(trackId(q), pass);
  }

  function answerMcq(q, i) {
    if (S.passedNow || S.answered) return;
    const pass = i === q.answer;
    $('#answer').querySelectorAll('.choice').forEach((d) => {
      const k = +d.dataset.i;
      if (k === q.answer) d.classList.add('right');
      else if (k === i) d.classList.add('wrong');
    });
    verdict(pass, pass ? 'correct' : 'wrong');
    if (q.explain) $('#results').innerHTML = `<div class="md" style="font-size:16px;padding-top:8px">${md(q.explain)}</div>`;
    S.passedNow = true; // any key/run moves on
    record(trackId(q), pass);
  }
  const normText = (s) => s.replace(/;+/g, ' ').replace(/\s+/g, ' ').replace(/\s*([()\[\]])\s*/g, '$1').replace(/\s*(->|:)\s*/g, ' $1 ').trim();
  function answerText(q) {
    const v = $('#textans').value;
    const pass = (q.accept || []).some((a) => normText(a) === normText(v)) ||
      (q.accept || []).some((a) => normText(a).toLowerCase() === normText(v).toLowerCase() && q.caseInsensitive);
    verdict(pass, pass ? 'correct' : 'wrong');
    $('#results').innerHTML = `<div class="res">answer <span class="v">${esc(q.accept[0])}</span></div>` +
      (q.explain ? `<div class="md" style="font-size:16px">${md(q.explain)}</div>` : '');
    S.passedNow = true;
    record(trackId(q), pass);
  }

  async function reveal(q) {
    S.revealed = true;
    if (!S.passedNow && !q.generated) { const a = att(q.id); a.last = 'fail'; a.n++; save(); stat(); }
    const box = $('#reveal');
    if (q.type === 'code') { box.innerHTML = `<div class="label">solution</div>${code(q.solution || '')}`; return; }
    if (q.type === 'mcq') { answerMcq(q, -1); return; }
    if (q.type === 'text') { box.innerHTML = `<div class="label">answer</div>${code(q.accept.join('\n'))}${q.explain ? md(q.explain) : ''}`; return; }
    box.innerHTML = '<p class="muted">…</p>';
    if (q.type === 'predict') {
      const r = await post(specFor(q, ''));
      box.innerHTML = `<div class="label">answer</div>${code(r.expected || r.error || '?')}`;
    } else if (q.type === 'step') {
      const r = await post({ type: 'trace', lang: q.lang, setup: q.setup || '', expr: q.expr });
      const txt = (r.steps || []).map((s, i) => (i ? '=> ' : '   ') + s.replace(/\n/g, '\n   ')).join('\n');
      box.innerHTML = `<div class="label">steps</div>${code(txt)}`;
    }
  }

  // ---------- keys ----------
  document.addEventListener('keydown', (e) => {
    if (S.mode !== 'drill' || !S.cur) return;
    const mod = e.metaKey || e.ctrlKey;
    if (e.altKey && e.code === 'KeyN') { e.preventDefault(); next(); return; }
    if (S.cur.type === 'mcq') {
      if (/^[1-9]$/.test(e.key) && !S.passedNow) { answerMcq(S.cur, +e.key - 1); return; }
      if ((mod && e.key === 'Enter') || (S.passedNow && e.key === 'Enter')) { e.preventDefault(); next(); }
    } else if (S.cur.type === 'text' && mod && e.key === 'Enter' && S.passedNow) { e.preventDefault(); next(); }
  });
  $('#run').onclick = () => run(false);
  $('#next').onclick = () => next();

  // ---------- boot ----------
  async function boot() {
    const [bank, state] = await Promise.all([fetch('/api/bank').then((r) => r.json()), fetch('/api/state').then((r) => r.json())]);
    S.bank = bank.questions.filter((q) => q && q.id && q.type);
    S.bank.forEach((q) => { S.byId[q.id] = q; });
    bank.notes.forEach((n) => { S.notes[n.id] = n.md; });
    if (state && state.attempts) {
      S.prog = Object.assign(S.prog, state);
      S.prog.settings = Object.assign({ from: 1, to: 23, types: TYPES.slice() }, state.settings || {});
    }
    buildBar(); buildNotesNav(); stat();
    next();
  }
  boot();
})();
