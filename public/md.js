// Minimal markdown: headings, lists, tables, fenced code, inline code/bold/italic.
(function () {
  const { highlight, esc } = window.RKT;

  function inline(s) {
    const parts = s.split(/(`[^`]*`)/);
    return parts.map((p) => {
      if (p.startsWith('`') && p.endsWith('`') && p.length > 1) return `<code>${highlight(p.slice(1, -1))}</code>`;
      let h = esc(p);
      h = h.replace(/\*\*([^*]+)\*\*/g, '<b>$1</b>');
      h = h.replace(/(^|[^*\w])\*([^*\s][^*]*)\*(?!\w)/g, '$1<i>$2</i>');
      h = h.replace(/\[([^\]]+)\]\((https?:[^)]+)\)/g, '<a href="$2" target="_blank" rel="noreferrer">$1</a>');
      return h;
    }).join('');
  }

  function code(src) { return `<pre class="code"><code>${highlight(src)}</code></pre>`; }

  function md(src) {
    const L = (src || '').replace(/\r/g, '').split('\n');
    let out = '';
    let i = 0;
    while (i < L.length) {
      const l = L[i];
      if (/^\s*```/.test(l)) {
        const buf = [];
        i++;
        while (i < L.length && !/^\s*```/.test(L[i])) buf.push(L[i++]);
        i++;
        out += code(buf.join('\n'));
      } else if (/^#{1,3} /.test(l)) {
        const n = l.match(/^#+/)[0].length;
        out += `<h${n}>${inline(l.slice(n + 1))}</h${n}>`;
        i++;
      } else if (/^\s*([-*]|\d+\.) /.test(l)) {
        const ordered = /^\s*\d+\. /.test(l);
        const items = [];
        while (i < L.length && (/^\s*([-*]|\d+\.) /.test(L[i]) || (/^\s{2,}\S/.test(L[i]) && items.length))) {
          if (/^\s*([-*]|\d+\.) /.test(L[i])) items.push(L[i].replace(/^\s*([-*]|\d+\.) /, ''));
          else items[items.length - 1] += ' ' + L[i].trim();
          i++;
        }
        const tag = ordered ? 'ol' : 'ul';
        out += `<${tag}>${items.map((x) => `<li>${inline(x)}</li>`).join('')}</${tag}>`;
      } else if (/^\s*\|/.test(l)) {
        const rows = [];
        while (i < L.length && /^\s*\|/.test(L[i])) rows.push(L[i++]);
        const cells = (r) => r.trim().replace(/^\||\|$/g, '').split('|').map((c) => c.trim());
        let html = '<table>';
        rows.forEach((r, k) => {
          if (/^\s*\|[\s:|-]+\|?\s*$/.test(r)) return;
          const tag = k === 0 && rows[1] && /^\s*\|[\s:|-]+\|?\s*$/.test(rows[1]) ? 'th' : 'td';
          html += '<tr>' + cells(r).map((c) => `<${tag}>${inline(c)}</${tag}>`).join('') + '</tr>';
        });
        out += html + '</table>';
      } else if (l.trim() === '') {
        i++;
      } else {
        const buf = [];
        while (i < L.length && L[i].trim() !== '' && !/^\s*(```|#{1,3} |[-*] |\d+\. |\|)/.test(L[i])) buf.push(L[i++]);
        out += `<p>${inline(buf.join(' '))}</p>`;
      }
    }
    return out;
  }
  window.MD = { md, code, inline };
})();
