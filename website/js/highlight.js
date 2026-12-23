/* ==========================================================================
   highlight.js — a tiny, dependency-free syntax highlighter.
   Supports: python, bash, json, yaml, bibtex, text.
   Tokenises the element's textContent with sticky regexes and rebuilds the
   markup with <span class="t-*"> wrappers (escaping everything else).
   ========================================================================== */

const escapeHtml = (s) => s.replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]));

const PY_KEYWORDS = /(?:import|from|as|def|class|return|if|elif|else|for|while|in|not|and|or|is|None|True|False|with|try|except|finally|lambda|yield|pass|break|continue|raise|global|assert|print)\b/y;

/** Rule sets: [className | null, stickyRegex]. First match wins. */
const RULES = {
  python: [
    ['com', /#[^\n]*/y],
    ['str', /(?:[rfbuRFBU]{0,2})(?:"""[\s\S]*?"""|'''[\s\S]*?'''|"(?:\\.|[^"\\\n])*"|'(?:\\.|[^'\\\n])*')/y],
    ['kw', PY_KEYWORDS],
    ['num', /\d+(?:\.\d+)?\b/y],
    ['fn', /[A-Za-z_]\w*(?=\s*\()/y],
    [null, /[A-Za-z_]\w*/y],
    ['punc', /[()[\]{},.:=*]/y],
  ],
  json: [
    ['key', /"(?:\\.|[^"\\\n])*"(?=\s*:)/y],
    ['str', /"(?:\\.|[^"\\\n])*"/y],
    ['num', /-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?/y],
    ['kw', /(?:true|false|null)\b/y],
    ['punc', /[{}[\],:]/y],
  ],
  yaml: [
    ['com', /#[^\n]*/y],
    ['key', /[A-Za-z_][\w-]*(?=:)/y],
    ['str', /"(?:\\.|[^"\\\n])*"|'[^'\n]*'/y],
    ['num', /\d+(?:\.\d+)*(?:-\d+)*/y],
    ['punc', /[:\-]/y],
  ],
  bibtex: [
    ['kw', /@\w+/y],
    ['key', /[a-z]+(?=\s*=)/y],
    ['str', /\{[^\n]*\}(?=,?\n|,?$)/y],
    ['num', /\d+/y],
    ['punc', /[{}=,]/y],
  ],
  text: [],
};

/** Bash needs a little state: the first word of a command is a "cmd". */
function highlightBash(src) {
  let out = '';
  let i = 0;
  let expectCmd = true;
  const n = src.length;
  const re = {
    com: /#[^\n]*/y,
    str: /"(?:\\.|[^"\\])*"|'[^']*'/y,
    placeholder: /<[A-Za-z_][\w-]*>/y,
    variable: /\$\{?[A-Za-z_]\w*\}?/y,
    flag: /--?[A-Za-z][\w-]*(?:=[^\s]*)?/y,
    word: /[^\s|;&#"'<>]+/y,
    sep: /&&|\|\||[|;]/y,
  };
  const at = (r) => { r.lastIndex = i; const m = r.exec(src); return m ? m[0] : null; };

  while (i < n) {
    const ch = src[i];
    if (ch === '\n') { out += ch; i++; expectCmd = true; continue; }
    if (ch === ' ' || ch === '\t') { out += ch; i++; continue; }
    let m;
    // comments only at token boundaries
    if ((m = at(re.com))) { out += `<span class="t-com">${escapeHtml(m)}</span>`; i += m.length; continue; }
    if ((m = at(re.sep))) { out += `<span class="t-punc">${escapeHtml(m)}</span>`; i += m.length; expectCmd = true; continue; }
    if ((m = at(re.str))) { out += `<span class="t-str">${escapeHtml(m)}</span>`; i += m.length; expectCmd = false; continue; }
    if ((m = at(re.placeholder))) { out += `<span class="t-var">${escapeHtml(m)}</span>`; i += m.length; continue; }
    if ((m = at(re.variable))) { out += `<span class="t-var">${escapeHtml(m)}</span>`; i += m.length; continue; }
    if (!expectCmd && (m = at(re.flag))) { out += `<span class="t-flag">${escapeHtml(m)}</span>`; i += m.length; continue; }
    if ((m = at(re.word))) {
      if (expectCmd) {
        out += `<span class="t-cmd">${escapeHtml(m)}</span>`;
        expectCmd = m === 'sudo'; // the next word after sudo is the real command
      } else {
        out += escapeHtml(m);
      }
      i += m.length;
      continue;
    }
    out += escapeHtml(ch);
    i++;
  }
  return out;
}

function highlightGeneric(src, rules) {
  let out = '';
  let i = 0;
  let plain = '';
  const flush = () => { if (plain) { out += escapeHtml(plain); plain = ''; } };
  outer: while (i < src.length) {
    for (const [cls, re] of rules) {
      re.lastIndex = i;
      const m = re.exec(src);
      if (m && m[0].length) {
        flush();
        out += cls ? `<span class="t-${cls}">${escapeHtml(m[0])}</span>` : escapeHtml(m[0]);
        i += m[0].length;
        continue outer;
      }
    }
    plain += src[i];
    i++;
  }
  flush();
  return out;
}

/** Highlight source text in a given language and return HTML. */
export function highlight(src, lang) {
  if (lang === 'bash' || lang === 'sh' || lang === 'shell') return highlightBash(src);
  const rules = RULES[lang] || RULES.text;
  return highlightGeneric(src, rules);
}

/** Highlight every <pre class="hl" data-lang="..."> inside root. */
export function highlightAll(root = document) {
  root.querySelectorAll('pre.hl[data-lang]').forEach((pre) => highlightElement(pre));
}

/** (Re-)highlight one <pre>; keeps the raw text in data-raw for copy buttons. */
export function highlightElement(pre) {
  const code = pre.querySelector('code') || pre;
  const raw = code.textContent;
  pre.dataset.raw = raw;
  code.innerHTML = highlight(raw, pre.dataset.lang);
}
