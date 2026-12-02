#!/usr/bin/env node
// Writes API.md: every public method of every class of this repository, with
// the first sentence of its ABAP Doc and its parameters. The document is
// generated - change the ABAP Doc in the class, then run `npm run api`.
//
//   node .github/scripts/api-doc.mjs           write API.md
//   node .github/scripts/api-doc.mjs --check   fail if API.md is not current
//   node .github/scripts/api-doc.mjs --html <dir>  write <dir>/index.html, the same content as a page,
//                                                  and <dir>/api.json, the same as data
//   node .github/scripts/api-doc.mjs --missing     list public methods without ABAP Doc
//
// .github/api-doc.json: title and intro, the folders left out, the groups of
// the class table (by folder), a text per class that has no ABAP Doc of its
// own, the parameters every method has (named once, not per row) and, for a
// class with many methods, the topics its methods are sorted into by prefix.
import { readFileSync, writeFileSync, readdirSync, statSync, existsSync, mkdirSync } from 'node:fs';
import { join, relative, dirname } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = join(dirname(fileURLToPath(import.meta.url)), '..', '..');
const cfg = JSON.parse(readFileSync(join(root, '.github', 'api-doc.json'), 'utf8'));

function walk(dir) {
  const out = [];
  for (const name of readdirSync(dir).sort()) {
    const p = join(dir, name);
    if (statSync(p).isDirectory()) out.push(...walk(p));
    else if (/\.(clas|intf)\.abap$/.test(name)) out.push(p);
  }
  return out;
}

const esc = (s) => s.replace(/\|/g, '\\|').replace(/</g, '&lt;').replace(/>/g, '&gt;');

// the text of a "! block up to the first @parameter / @raising
function docText(lines) {
  const text = [];
  for (const l of lines) {
    if (/^@/.test(l)) break;
    text.push(l);
  }
  return text.join(' ').replace(/<\/?[a-z]+[^>]*>/gi, '').replace(/\s+/g, ' ').trim();
}

// what a row says: the first sentence, and of a long one the part in front of
// its first colon, semicolon or dash - the rest is in the class
function brief(text) {
  const t = text.split(/(?<!\b(?:e\.g|i\.e|etc|incl|resp|vs))\.\s+/)[0].replace(/\.$/, '');
  if (t.length <= 150) return t;
  const depth = (i) => (t.slice(0, i).match(/\(/g) || []).length - (t.slice(0, i).match(/\)/g) || []).length;
  const cut = [...t.matchAll(/: | - |; /g)].map((m) => m.index).filter((i) => i >= 40 && i <= 150 && depth(i) === 0);
  if (cut.length) return t.slice(0, cut[cut.length - 1]);
  return `${t.slice(0, t.lastIndexOf(' ', 150))} ...`;
}

// the statements of the public section: [{ doc: [...], text }] - comments and
// pragmas taken out, literals kept, the "! lines in front of a statement kept
function statements(path) {
  const src = readFileSync(path, 'utf8').split(/\r?\n/);
  const out = []; let doc = []; let cur = ''; let lit = null; let inPublic = false; let header = null;
  let start = 0; let no = 0;
  // where each method is implemented: the line of its METHOD statement
  const impl = new Map();
  src.forEach((l, i) => { const m = /^\s*METHOD\s+([A-Za-z0-9_]+)(?:\s+##\S+)*\s*\./i.exec(l); if (m && !impl.has(m[1].toLowerCase())) impl.set(m[1].toLowerCase(), i + 1); });
  const flush = () => {
    const text = cur.replace(/\s+/g, ' ').trim(); cur = '';
    if (!text) return;
    if (/^(CLASS|INTERFACE)\s/i.test(text) && !header) { header = { doc, text }; doc = []; if (/^INTERFACE/i.test(text)) inPublic = true; return; }
    if (/^PUBLIC SECTION$/i.test(text)) { inPublic = true; doc = []; return; }
    if (/^(PROTECTED|PRIVATE) SECTION$/i.test(text) || /^END(CLASS|INTERFACE)$/i.test(text)) { inPublic = false; doc = []; return 'end'; }
    if (inPublic) out.push({ doc, text, line: start });
    doc = [];
  };
  for (const line of src) {
    no++;
    const t = line.trim();
    if (!lit && !cur.trim() && t.startsWith('"!')) { doc.push(t.slice(2).trim()); continue; }
    if (!lit && (line.startsWith('*') || t.startsWith('"'))) { if (!cur.trim() && !t.startsWith('"!')) doc = []; continue; }
    for (let i = 0; i < line.length; i++) {
      const ch = line[i];
      if (!cur.trim() && /\S/.test(ch)) start = no;
      if (lit) { cur += ch; if (ch === lit) lit = null; continue; }
      if (ch === "'" || ch === '`' || ch === '|') { lit = ch; cur += ch; continue; }
      if (ch === '"') break;
      if (ch === '.' && (i + 1 === line.length || /\s/.test(line[i + 1]))) { if (flush() === 'end') return { header, list: out, impl }; continue; }
      cur += ch;
    }
    cur += ' ';
  }
  return { header, list: out, impl };
}

const SECTIONS = ['IMPORTING', 'EXPORTING', 'CHANGING', 'RETURNING', 'RAISING'];

// the words of a statement, a literal ('..', `..`, |..|) as one word
function words(text) {
  return text.match(/'(?:[^']|'')*'|`(?:[^`]|``)*`|\|[^|]*\||\S+/g) || [];
}

function parseParams(decl) {
  const groups = { IMPORTING: [], EXPORTING: [], CHANGING: [], RETURNING: [], RAISING: [] };
  const tok = words(decl).filter((t) => !/^##/.test(t));
  const isType = (t) => /^(TYPE|LIKE)$/i.test(t || '');
  let cur = null; let p = null; let part = null;
  for (let i = 0; i < tok.length; i++) {
    const u = tok[i].toUpperCase();
    if (SECTIONS.includes(u)) { cur = u; p = null; continue; }
    if (!cur) continue;
    if (cur === 'RAISING') { groups.RAISING.push(tok[i].toLowerCase()); continue; }
    // a parameter is the word in front of TYPE or LIKE
    // (`type TYPE clike` is a parameter called type: the word in front of it is not one)
    if (isType(tok[i + 1]) && !isType(tok[i + 2]) && !(part === 'type' && p && p.type.length === 0)) {
      let name = tok[i].replace(/^!/, '');
      const m = /^(?:VALUE|REFERENCE)\((.*)\)$/i.exec(name);
      if (m) name = m[1];
      p = { name: name.toLowerCase(), optional: false, type: [], def: null }; part = null;
      groups[cur].push(p);
      continue;
    }
    if (!p) continue;
    if (isType(tok[i])) { part = 'type'; if (u === 'LIKE') p.type.push('LIKE'); continue; }
    if (u === 'OPTIONAL') { p.optional = true; part = null; continue; }
    if (u === 'DEFAULT' && part !== 'def' && !/^(WITH)$/i.test(tok[i - 1])) { p.optional = true; part = 'def'; continue; }
    if (part === 'type') p.type.push(tok[i]);
    else if (part === 'def' && p.def === null) p.def = tok[i];
  }
  const tidy = (t) => t.map((x) => (/^[A-Z-]+$/.test(x) ? x : x.toLowerCase())).join(' ');
  for (const g of SECTIONS.slice(0, 4)) for (const q of groups[g]) q.type = tidy(q.type);
  return groups;
}

// TYPES statements -> [{ name, def }]; a structure lists its components
function parseTypes(text) {
  const out = []; let struct = null;
  const body = text.replace(/^TYPES:?\s*/i, '');
  for (const part of body.split(/,\s+/)) {
    const t = part.trim(); let m;
    if ((m = /^BEGIN OF (\S+)/i.exec(t))) { if (!struct) struct = { name: m[1].toLowerCase(), comps: [], depth: 0 }; else struct.depth++; continue; }
    if (/^END OF /i.test(t)) { if (struct && struct.depth === 0) { out.push({ name: struct.name, comps: struct.comps }); struct = null; } else if (struct) struct.depth--; continue; }
    if (!(m = /^(\S+)\s+(TYPE|LIKE)\s+(.*)$/i.exec(t))) { if (struct && /^INCLUDE /i.test(t)) struct.comps.push({ name: '...', type: t.toLowerCase() }); continue; }
    const type = m[3].replace(/\s+##\S+/g, '').split(' ').map((x) => (/^[A-Z-]+$/.test(x) ? x : x.toLowerCase())).join(' ');
    if (struct) { if (struct.depth === 0) struct.comps.push({ name: m[1].toLowerCase(), type }); } else out.push({ name: m[1].toLowerCase(), def: type });
  }
  return out;
}

function parseFile(path) {
  const { header, list, impl } = statements(path);
  if (!header) return { name: null, methods: [] };
  const name = /^(?:CLASS|INTERFACE)\s+(\S+)/i.exec(header.text)[1].toLowerCase();
  const methods = []; const types = [];
  for (const st of list) {
    let m;
    if (/^TYPES\b/i.test(st.text)) { types.push(...parseTypes(st.text)); continue; }
    if (!(m = /^(CLASS-METHODS|METHODS):?\s+(.*)$/i.exec(st.text))) continue;
    const isStatic = /^CLASS-/i.test(m[1]);
    const mm = /^(\S+)\s*(.*)$/.exec(m[2]);
    const mname = mm[1].toLowerCase();
    if (/\bREDEFINITION\b/i.test(mm[2]) || mname === 'class_constructor') continue;
    methods.push({ name: mname, isStatic, text: docText(st.doc), line: st.line, implLine: impl.get(mname) || null, ...parseParams(mm[2]) });
  }
  return { name, classDoc: docText(header.doc), methods, types, path: relative(root, path).replace(/\\/g, '/') };
}

const hidden = new Set(cfg.commonParams || []);
const names = (list) => list.filter((p) => !hidden.has(p.name))
  .map((p) => ({ name: p.optional ? `[${p.name}]` : p.name, type: p.type + (p.def !== null ? ` = ${p.def}` : '') }));

// classes -> [{ group, name, what, path, topics: [{ title, methods: [{ name, text, ins, outs, instance }] }] }]
function model() {
  const files = walk(join(root, 'src')).filter((f) => !cfg.exclude.some((e) => relative(root, f).replace(/\\/g, '/').startsWith(e)));
  const classes = files.map(parseFile).filter((c) => c.name && c.methods.length);
  const out = []; const problems = [];
  for (const g of cfg.groups) {
    for (const c of classes.filter((x) => !x.used && x.path.startsWith(g.path))) {
      c.used = true;
      const what = cfg.classText?.[c.name] || c.classDoc.split(/(?<=[a-z)])[.:]\s/)[0].replace(/\.$/, '');
      if (!what) problems.push(`${c.name}: no ABAP Doc in front of its definition and no classText in .github/api-doc.json`);
      const anyInstance = c.methods.some((m) => !m.isStatic && m.name !== 'constructor');
      const methods = c.methods.map((m) => {
        if (!m.text) problems.push(`${c.name}=>${m.name}: no ABAP Doc`);
        return { name: m.name, text: brief(m.text), instance: anyInstance && !m.isStatic, line: m.line, implLine: m.implLine,
                 ins: names([...m.IMPORTING, ...m.CHANGING]), outs: names([...m.EXPORTING, ...m.CHANGING, ...m.RETURNING]) };
      });
      const spec = cfg.topics?.[c.name];
      let topics = [{ title: '', methods }];
      if (spec) {
        topics = spec.map((t) => ({ title: t.title, prefixes: t.prefixes, methods: [] }));
        const other = { title: 'Other', methods: [] };
        for (const m of methods) {
          // the longest prefix wins, so `bal_` and `b` can both be named
          let best = null; let len = -1;
          for (const t of topics) for (const p of t.prefixes) if (m.name.startsWith(p) && p.length > len) { best = t; len = p.length; }
          (best || other).methods.push(m);
        }
        topics = [...topics, other].filter((t) => t.methods.length);
      }
      out.push({ group: g.title, name: c.name, what, path: c.path, count: methods.length, topics, types: c.types });
    }
  }
  const left = classes.filter((c) => !c.used).map((c) => c.name);
  if (left.length) problems.push(`in no group of .github/api-doc.json: ${left.join(', ')}`);
  return { classes: out, problems };
}

const code = (list) => list.map((p) => `\`${p.name}\` ${esc(p.type)}`).join('<br>');
const typeDef = (t) => (t.comps ? t.comps.map((c) => `\`${c.name}\` ${esc(c.type)}`).join('<br>') : esc(t.def));
const slug = (s) => s.toLowerCase().replace(/[^a-z0-9]+/g, '-').replace(/^-|-$/g, '');

function markdown(classes) {
  const out = [`# ${cfg.title}`, '', ...cfg.intro.flatMap((p) => [p, '']), '## How to read this', ''];
  out.push('- One section per class, one row per public method, in the order of the source.');
  out.push('- **In** are the importing and changing parameters, **Out** the exporting, changing and returning ones, each with its type. `[name]` is optional, `= value` its default.');
  out.push('- A type `ty_...` is a public type of the same class, listed under **Types** at the end of its section; `class=>ty_...` is one of another class.');
  out.push('- Every method is static unless its row says *instance*.');
  for (const l of cfg.notes || []) out.push(`- ${l}`);
  out.push('- This file is generated from the ABAP Doc of the classes (`npm run api`). Change the comment in the class, not this file.', '');
  out.push('## Classes', '', '| Area | Class | What it is for | Methods |', '|---|---|---|---|');
  for (const c of classes) out.push(`| ${c.group} | [\`${c.name}\`](#${c.name}) | ${esc(c.what)} | ${c.count} |`);
  out.push('');
  for (const c of classes) {
    out.push(`## ${c.name}`, '', `${c.what}. Source: [${c.path}](${c.path})`, '');
    if (c.topics.length > 1) out.push(c.topics.map((t) => `[${t.title}](#${slug(`${c.name} ${t.title}`)})`).join(' · '), '');
    for (const t of c.topics) {
      if (t.title) out.push(`### <a id="${slug(`${c.name} ${t.title}`)}"></a>${t.title}`, '');
      out.push('| Method | What it does | In | Out |', '|---|---|---|---|');
      for (const m of t.methods) out.push(`| \`${m.name}\`${m.instance ? ' *(instance)*' : ''} | ${esc(m.text)} | ${code(m.ins)} | ${code(m.outs)} |`);
      out.push('');
    }
    if (c.types.length) {
      out.push(`### <a id="${slug(`${c.name} types`)}"></a>Types`, '', '| Type | Definition |', '|---|---|');
      for (const t of c.types) out.push(`| \`${t.name}\` | ${typeDef(t)} |`);
      out.push('');
    }
  }
  return out.join('\n');
}

const h = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
// `code` and [text](url) of the config texts
const inline = (s) => h(s).replace(/`([^`]+)`/g, '<code>$1</code>').replace(/\*\*([^*]+)\*\*/g, '<b>$1</b>')
  .replace(/\[([^\]]+)\]\(([^)]+)\)/g, '<a href="$2">$1</a>');

function html(classes) {
  const total = classes.reduce((a, c) => a + c.count, 0);
  const params = (list) => list.map((p) => `<div><code>${h(p.name)}</code> <span class="t">${h(p.type)}</span></div>`).join('');
  const nav = []; let last = null;
  for (const c of classes) {
    if (c.group !== last) { nav.push(`<h4>${h(c.group)}</h4>`); last = c.group; }
    nav.push(`<a href="#${c.name}">${h(c.name.replace(cfg.navStrip || '', ''))}<span>${c.count}</span></a>`);
    if (c.topics.length > 1) for (const t of c.topics) nav.push(`<a class="sub" href="#${slug(`${c.name} ${t.title}`)}">${h(t.title)}<span>${t.methods.length}</span></a>`);
  }
  const body = [];
  for (const c of classes) {
    // ?plain=1: GitHub then shows the file as source, where a line anchor always lands
    const src = `${cfg.repository}/blob/${cfg.branch || 'main'}/${c.path}?plain=1`;
    body.push(`<section class="class" id="${c.name}"><h2>${h(c.name)}</h2>`);
    body.push(`<p class="what">${inline(c.what)}. <a href="${cfg.repository}/blob/main/${c.path}">Source</a></p>`);
    for (const t of c.topics) {
      body.push(`<div class="topic"${t.title ? ` id="${slug(`${c.name} ${t.title}`)}"` : ''}>`);
      if (t.title) body.push(`<h3>${h(t.title)}</h3>`);
      body.push('<table><thead><tr><th>Method</th><th>What it does</th><th>In</th><th>Out</th></tr></thead><tbody>');
      for (const m of t.methods) {
        body.push(`<tr data-s="${h(`${m.name} ${m.text}`.toLowerCase())}"><td><a class="m" href="${src}#L${m.line}" title="Definition in ${h(c.path)}"><code>${h(m.name)}</code></a>${m.instance ? ' <i>instance</i>' : ''}<div class="go"><a href="${src}#L${m.line}">definition</a>${m.implLine ? ` · <a href="${src}#L${m.implLine}">implementation</a>` : ''}</div></td><td>${h(m.text)}</td><td>${params(m.ins)}</td><td>${params(m.outs)}</td></tr>`);
      }
      body.push('</tbody></table></div>');
    }
    if (c.types.length) {
      body.push('<details class="types"><summary>Types (' + c.types.length + ')</summary><table><thead><tr><th>Type</th><th>Definition</th></tr></thead><tbody>');
      for (const t of c.types) {
        const def = t.comps ? t.comps.map((x) => `<div><code>${h(x.name)}</code> <span class="t">${h(x.type)}</span></div>`).join('') : `<span class="t">${h(t.def)}</span>`;
        body.push(`<tr><td><code class="m">${h(t.name)}</code></td><td>${def}</td></tr>`);
      }
      body.push('</tbody></table></details>');
    }
    body.push('</section>');
  }
  const notes = ['<b>In</b> are the importing and changing parameters, <b>Out</b> the exporting, changing and returning ones, each with its type. <code>[name]</code> is optional, <code>= value</code> its default.',
    'A method name opens its <b>definition</b> in the class on GitHub, the link below it the <b>implementation</b>.',
    'A type <code>ty_...</code> is a public type of the same class, listed under <b>Types</b> at the end of its section. The whole API as data: <a href="api.json">api.json</a>.',
    'Every method is static unless its row says <i>instance</i>.', ...(cfg.notes || []).map(inline)];
  return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>${h(cfg.title)}</title>
<style>
:root { --bg:#fff; --fg:#1f2328; --mute:#59636e; --line:#d1d9e0; --soft:#f6f8fa; --acc:#0969da; }
@media (prefers-color-scheme: dark) { :root { --bg:#0d1117; --fg:#e6edf3; --mute:#9198a1; --line:#3d444d; --soft:#151b23; --acc:#4493f8; } }
* { box-sizing:border-box; }
body { margin:0; background:var(--bg); color:var(--fg); font:15px/1.5 -apple-system,BlinkMacSystemFont,"Segoe UI",Helvetica,Arial,sans-serif; }
a { color:var(--acc); text-decoration:none; } a:hover { text-decoration:underline; }
code { font:13px ui-monospace,SFMono-Regular,Menlo,Consolas,monospace; }
.layout { display:grid; grid-template-columns:270px minmax(0,1fr); }
nav { position:sticky; top:0; height:100vh; overflow:auto; padding:20px 16px; border-right:1px solid var(--line); background:var(--soft); }
nav .name { font-weight:600; font-size:17px; margin-bottom:12px; }
nav h4 { margin:16px 0 4px; font-size:11px; letter-spacing:.06em; text-transform:uppercase; color:var(--mute); }
nav a { display:flex; justify-content:space-between; gap:8px; padding:2px 6px; border-radius:6px; color:var(--fg); font:13px ui-monospace,SFMono-Regular,Menlo,Consolas,monospace; }
nav a span { color:var(--mute); }
nav a.sub { padding-left:18px; font:13px/1.5 -apple-system,BlinkMacSystemFont,"Segoe UI",Helvetica,Arial,sans-serif; color:var(--mute); }
nav a:hover { background:var(--line); text-decoration:none; }
main { padding:32px 40px 80px; max-width:1300px; }
h1 { margin:0 0 8px; font-size:30px; }
.intro p { margin:0 0 10px; max-width:860px; }
.notes { margin:14px 0 22px; padding:12px 16px 12px 34px; background:var(--soft); border:1px solid var(--line); border-radius:8px; color:var(--mute); font-size:14px; max-width:860px; }
#q { width:100%; max-width:860px; padding:10px 14px; font-size:15px; color:var(--fg); background:var(--bg); border:1px solid var(--line); border-radius:8px; }
#q:focus { outline:2px solid var(--acc); outline-offset:-1px; }
#n { margin:6px 2px 0; color:var(--mute); font-size:13px; }
h2 { margin:44px 0 4px; padding-top:8px; font:600 20px ui-monospace,SFMono-Regular,Menlo,Consolas,monospace; overflow-wrap:anywhere; }
.what { margin:0 0 12px; color:var(--mute); }
h3 { margin:22px 0 6px; font-size:15px; }
table { width:100%; border-collapse:collapse; font-size:14px; }
th { text-align:left; font-weight:600; color:var(--mute); font-size:12px; padding:6px 10px; border-bottom:1px solid var(--line); }
td { padding:6px 10px; border-bottom:1px solid var(--line); vertical-align:top; }
td:first-child { white-space:nowrap; } td:nth-child(2) { min-width:260px; }
td:nth-child(3), td:nth-child(4) { width:24%; overflow-wrap:anywhere; }
.t { color:var(--mute); font:12px ui-monospace,SFMono-Regular,Menlo,Consolas,monospace; }
details.types { margin-top:14px; } details.types summary { cursor:pointer; color:var(--mute); font-size:14px; } details.types td:nth-child(2) { width:auto; }
.m, .m code { color:var(--acc); font-weight:600; }
.go { font-size:12px; margin-top:2px; } .go, .go a { color:var(--mute); } .go a:hover { color:var(--acc); }
i { color:var(--mute); font-size:12px; }
[hidden] { display:none !important; }
@media (max-width:900px) { .layout { display:block; } nav { position:static; height:auto; border-right:0; border-bottom:1px solid var(--line); } main { padding:20px 14px 60px; } td:first-child { white-space:normal; } }
</style>
</head>
<body>
<div class="layout">
<nav><div class="name">${h(cfg.title)}</div><a href="${cfg.repository}">GitHub repository</a>${nav.join('')}</nav>
<main>
<h1>${h(cfg.title)}</h1>
<div class="intro">${cfg.intro.map((p) => `<p>${inline(p)}</p>`).join('')}</div>
<ul class="notes">${notes.map((n) => `<li>${n}</li>`).join('')}</ul>
<input id="q" type="search" placeholder="Search ${total} methods - name or description" autocomplete="off" autofocus>
<div id="n">${classes.length} classes, ${total} methods</div>
${body.join('\n')}
</main>
</div>
<script>
const q = document.getElementById('q'), n = document.getElementById('n');
const rows = [...document.querySelectorAll('.topic tbody tr')];
q.addEventListener('input', () => {
  const words = q.value.toLowerCase().split(/\\s+/).filter(Boolean);
  let hit = 0;
  for (const r of rows) { const ok = words.every((w) => r.dataset.s.includes(w)); r.hidden = !ok; if (ok) hit++; }
  for (const t of document.querySelectorAll('.topic')) t.hidden = !t.querySelector('tbody tr:not([hidden])');
  for (const s of document.querySelectorAll('section.class')) s.hidden = !s.querySelector('.topic tbody tr:not([hidden])');
  n.textContent = words.length ? hit + ' of ${total} methods' : '${classes.length} classes, ${total} methods';
});
</script>
</body>
</html>
`;
}

const { classes, problems } = model();
const total = classes.reduce((a, c) => a + c.count, 0);
const arg = (name) => { const i = process.argv.indexOf(name); return i < 0 ? null : process.argv[i + 1]; };
const target = join(root, 'API.md');
if (process.argv.includes('--missing')) {
  for (const p of problems) console.log(p);
  process.exit(problems.length ? 1 : 0);
}
if (problems.length) {
  console.error(problems.join('\n'));
  process.exit(1);
}
const text = markdown(classes);
if (process.argv.includes('--check')) {
  if (!existsSync(target) || readFileSync(target, 'utf8') !== text) {
    console.error('API.md is not current - run `npm run api` and commit the result.');
    process.exit(1);
  }
  console.log(`API.md is current (${classes.length} classes, ${total} methods).`);
} else if (arg('--html')) {
  const dir = join(root, arg('--html'));
  mkdirSync(dir, { recursive: true });
  writeFileSync(join(dir, 'index.html'), html(classes));
  writeFileSync(join(dir, 'api.json'), `${JSON.stringify({ title: cfg.title, repository: cfg.repository, notes: cfg.notes || [], classes }, null, 1)}\n`);
  console.log(`${arg('--html')}/index.html written (${classes.length} classes, ${total} methods).`);
} else {
  writeFileSync(target, text);
  console.log(`API.md written (${classes.length} classes, ${total} methods).`);
}
