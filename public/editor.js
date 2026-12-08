// Tiny Racket editor: textarea over a highlighted <pre>. No dependencies.
const KW = new Set(['define', 'define-struct', 'cond', 'else', 'local', 'lambda', 'λ', 'and', 'or', 'if',
  'check-expect', 'check-within', 'check-error', 'let', 'let*', 'letrec', 'require', 'when', 'unless']);
const INDENT2 = new Set(['define', 'lambda', 'λ', 'local', 'let', 'let*', 'letrec', 'define-struct', 'when', 'unless']);

function esc(s) { return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;'); }

// tokens: [type, text, start]
function tokenize(src) {
  const out = [];
  let i = 0;
  const n = src.length;
  while (i < n) {
    const c = src[i];
    const start = i;
    if (c === ';') {
      while (i < n && src[i] !== '\n') i++;
      out.push(['c', src.slice(start, i), start]);
    } else if (c === '#' && src[i + 1] === '|') {
      const j = src.indexOf('|#', i + 2);
      i = j < 0 ? n : j + 2;
      out.push(['c', src.slice(start, i), start]);
    } else if (c === '"') {
      i++;
      while (i < n && src[i] !== '"') { if (src[i] === '\\') i++; i++; }
      i = Math.min(n, i + 1);
      out.push(['s', src.slice(start, i), start]);
    } else if (c === '#' && src[i + 1] === '\\') {
      i += 3;
      while (i < n && /[a-zA-Z]/.test(src[i]) && /[a-zA-Z]/.test(src[i - 1])) i++;
      out.push(['s', src.slice(start, i), start]);
    } else if ('()[]{}'.includes(c)) {
      i++;
      out.push(['p', c, start]);
    } else if (/\s/.test(c)) {
      while (i < n && /\s/.test(src[i])) i++;
      out.push(['w', src.slice(start, i), start]);
    } else if (c === "'") {
      i++;
      if (src[i] === '(' || src[i] === '[') { out.push(['q', "'", start]); continue; }
      while (i < n && !/[\s()\[\]{}";]/.test(src[i])) i++;
      out.push(['q', src.slice(start, i), start]);
    } else {
      while (i < n && !/[\s()\[\]{}";]/.test(src[i])) i++;
      const w = src.slice(start, i);
      let t = 'i';
      if (KW.has(w)) t = 'k';
      else if (/^[-+]?(\d+\/\d+|\d*\.?\d+(e[-+]?\d+)?)$/.test(w) || /^#i/.test(w)) t = 'n';
      else if (w === 'true' || w === 'false' || w === 'empty' || w === '#t' || w === '#f' || w === '#true' || w === '#false') t = 'q';
      out.push([t, w, start]);
    }
  }
  return out;
}

function highlight(src, marks) {
  // marks: set of absolute positions to wrap with .pm
  let html = '';
  for (const [t, text, start] of tokenize(src)) {
    if (t === 'p' && marks && marks.has(start)) html += `<span class="p pm">${esc(text)}</span>`;
    else if (t === 'w' || t === 'i') html += esc(text);
    else html += `<span class="${t}">${esc(text)}</span>`;
  }
  return html;
}

// Find matching paren positions, skipping strings/comments
function parenPairs(src) {
  const pairs = new Map();
  const stack = [];
  for (const [t, text, start] of tokenize(src)) {
    if (t !== 'p') continue;
    if ('([{'.includes(text)) stack.push(start);
    else if (stack.length) { const o = stack.pop(); pairs.set(o, start); pairs.set(start, o); }
  }
  return pairs;
}

// indentation for a new line, given the text before it
function indentFor(before) {
  const toks = tokenize(before);
  const stack = [];
  for (let k = 0; k < toks.length; k++) {
    const [t, text] = toks[k];
    if (t !== 'p') continue;
    if ('([{'.includes(text)) stack.push(k);
    else stack.pop();
  }
  if (!stack.length) return 0;
  const k = stack[stack.length - 1];
  const pos = toks[k][2];
  const lineStart = before.lastIndexOf('\n', pos - 1) + 1;
  const col = pos - lineStart;
  if (toks[k][1] === '[') return col + 1;
  // head token
  let h = k + 1;
  while (h < toks.length && toks[h][0] === 'w' && !toks[h][1].includes('\n')) h++;
  if (h >= toks.length || toks[h][0] === 'w') return col + 1;
  const head = toks[h];
  if (head[0] === 'p') return col + 1; // ((... or ([
  const headName = head[1];
  if (INDENT2.has(headName)) return col + 2;
  // first argument on the same line?
  let a = h + 1;
  if (a < toks.length && toks[a][0] === 'w' && !toks[a][1].includes('\n')) {
    a++;
    if (a < toks.length) {
      const apos = toks[a][2];
      const aline = before.lastIndexOf('\n', apos - 1) + 1;
      if (aline === lineStart) return apos - lineStart;
    }
  }
  return headName === 'cond' ? col + 2 : col + 1;
}

class Editor {
  constructor(host, { onRun, onNext, stepMode } = {}) {
    this.host = host;
    host.innerHTML = '<div class="editor"><div class="gutter"></div><pre></pre><textarea spellcheck="false" autocapitalize="off" autocomplete="off"></textarea></div>';
    this.ta = host.querySelector('textarea');
    this.pre = host.querySelector('pre');
    this.gut = host.querySelector('.gutter');
    this.onRun = onRun; this.onNext = onNext; this.stepMode = !!stepMode;
    this.ta.addEventListener('input', () => this.render());
    this.ta.addEventListener('scroll', () => this.sync());
    this.ta.addEventListener('keydown', (e) => this.key(e));
    ['click', 'keyup', 'select'].forEach((ev) => this.ta.addEventListener(ev, () => this.render()));
    this.onChange = null;
  }
  get value() { return this.ta.value; }
  set value(v) { this.ta.value = v; this.render(); }
  focus() { this.ta.focus(); }
  setPlaceholder(p) { this.ta.placeholder = p; }
  sync() {
    this.pre.scrollTop = this.ta.scrollTop; this.pre.scrollLeft = this.ta.scrollLeft;
    this.gut.style.transform = `translateY(${-this.ta.scrollTop}px)`;
  }
  render() {
    const v = this.ta.value;
    const marks = new Set();
    const caret = this.ta.selectionStart;
    if (this.ta.selectionStart === this.ta.selectionEnd) {
      const pairs = parenPairs(v);
      for (const p of [caret - 1, caret]) {
        if (pairs.has(p) && '()[]{}'.includes(v[p])) { marks.add(p); marks.add(pairs.get(p)); break; }
      }
    }
    this.pre.innerHTML = highlight(v, marks) + '\n';
    const lines = v.split('\n').length;
    let g = '';
    for (let i = 1; i <= lines; i++) g += i + '\n';
    this.gut.textContent = g;
    this.sync();
    if (this.onChange) this.onChange(v);
  }
  insert(text) {
    this.ta.focus();
    if (!document.execCommand('insertText', false, text)) {
      const { selectionStart: s, selectionEnd: e, value } = this.ta;
      this.ta.value = value.slice(0, s) + text + value.slice(e);
      this.ta.selectionStart = this.ta.selectionEnd = s + text.length;
    }
    this.render();
  }
  lineBounds(pos) {
    const v = this.ta.value;
    const s = v.lastIndexOf('\n', pos - 1) + 1;
    let e = v.indexOf('\n', pos); if (e < 0) e = v.length;
    return [s, e];
  }
  reindentLine(pos) {
    const v = this.ta.value;
    const [s, e] = this.lineBounds(pos);
    const line = v.slice(s, e);
    const lead = line.match(/^[ \t]*/)[0].length;
    const want = indentFor(v.slice(0, s));
    if (lead === want) return pos;
    this.ta.setSelectionRange(s, s + lead);
    this.insert(' '.repeat(want));
    return pos - lead + want;
  }
  key(e) {
    const ta = this.ta;
    const mod = e.metaKey || e.ctrlKey;
    if (mod && e.key === 'Enter') { e.preventDefault(); this.onRun && this.onRun(e.shiftKey); return; }
    if (e.altKey && (e.key === 'n' || e.code === 'KeyN')) { e.preventDefault(); this.onNext && this.onNext(); return; }
    if (mod && e.key === '/') { e.preventDefault(); this.toggleComment(); return; }
    const { selectionStart: s, selectionEnd: en, value: v } = ta;
    if (e.key === 'Tab') {
      e.preventDefault();
      if (s === en) {
        const p = this.reindentLine(s);
        const [ls] = this.lineBounds(p);
        const lead = ta.value.slice(ls).match(/^ */)[0].length;
        if (p < ls + lead) ta.setSelectionRange(ls + lead, ls + lead);
      } else {
        // reindent all selected lines
        let [ls] = this.lineBounds(s);
        let end = en;
        while (ls <= end) {
          const before = ta.value.length;
          this.reindentLine(ls);
          end += ta.value.length - before;
          const nl = ta.value.indexOf('\n', ls);
          if (nl < 0) break;
          ls = nl + 1;
        }
      }
      this.render();
      return;
    }
    if (e.key === 'Enter') {
      e.preventDefault();
      const before = v.slice(0, s);
      const lineStart = before.lastIndexOf('\n') + 1;
      const curLine = before.slice(lineStart);
      if (this.stepMode && !e.shiftKey && indentFor(before) === 0 && curLine.trim() !== '') {
        this.insert('\n=> ');
        return;
      }
      const ind = indentFor(before);
      // drop trailing spaces before newline
      this.insert('\n' + ' '.repeat(ind));
      return;
    }
    const pairs = { '(': ')', '[': ']', '"': '"' };
    if (pairs[e.key] && !mod) {
      const next = v[s];
      if (e.key === '"' && next === '"' && s === en) { e.preventDefault(); ta.setSelectionRange(s + 1, s + 1); this.render(); return; }
      e.preventDefault();
      const sel = v.slice(s, en);
      this.insert(e.key + sel + pairs[e.key]);
      ta.setSelectionRange(s + 1, s + 1 + sel.length);
      this.render();
      return;
    }
    if ((e.key === ')' || e.key === ']') && s === en && (v[s] === ')' || v[s] === ']')) {
      e.preventDefault();
      // type-over closing bracket (accept either kind)
      ta.setSelectionRange(s + 1, s + 1);
      this.render();
      return;
    }
    if (e.key === 'Backspace' && s === en && s > 0) {
      const a = v[s - 1], b = v[s];
      if ((a === '(' && b === ')') || (a === '[' && b === ']') || (a === '"' && b === '"')) {
        e.preventDefault();
        ta.setSelectionRange(s - 1, s + 1);
        this.insert('');
        return;
      }
    }
  }
  toggleComment() {
    const ta = this.ta;
    const v = ta.value;
    const [s] = this.lineBounds(ta.selectionStart);
    const [, e] = this.lineBounds(ta.selectionEnd);
    const lines = v.slice(s, e).split('\n');
    const all = lines.every((l) => /^\s*;/.test(l) || l.trim() === '');
    const out = lines.map((l) => (all ? l.replace(/^(\s*);+ ?/, '$1') : (l.trim() === '' ? l : ';; ' + l))).join('\n');
    ta.setSelectionRange(s, e);
    this.insert(out);
    ta.setSelectionRange(s, s + out.length);
  }
}

window.RKT = { Editor, highlight, tokenize, esc };
