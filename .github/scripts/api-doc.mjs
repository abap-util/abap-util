#!/usr/bin/env node
// Writes API.md: every public method of every class of this repository, with
// the first sentence of its ABAP Doc and its parameters. The document is
// generated - change the ABAP Doc in the class, then run `npm run api`.
//
//   node .github/scripts/api-doc.mjs           write API.md
//   node .github/scripts/api-doc.mjs --check   fail if API.md is not current
//   node .github/scripts/api-doc.mjs --html <dir>  write <dir>/index.html, the same content as a page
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
  const cut = [...t.matchAll(/: | - |; /g)].map((m) => m.index).filter((i) => i >= 40 && i <= 150);
  if (cut.length) return t.slice(0, cut[cut.length - 1]);
  return `${t.slice(0, t.lastIndexOf(' ', 150))} ...`;
}

function parseParams(decl) {
  // decl: everything between the method name and the closing period
  const groups = { IMPORTING: [], EXPORTING: [], CHANGING: [], RETURNING: [], RAISING: [] };
  let cur = null;
  const tokens = decl.replace(/"[^\n]*/g, '').split(/\s+/).filter(Boolean);
  for (let i = 0; i < tokens.length; i++) {
    const t = tokens[i].toUpperCase();
    if (t in groups) { cur = t; continue; }
    if (t === 'REDEFINITION' || t === 'ABSTRACT' || t === 'FINAL' || t === 'FOR' || t === 'DEFAULT' && cur === null) continue;
    if (!cur) continue;
    if (cur === 'RAISING') { groups.RAISING.push(tokens[i].toLowerCase()); continue; }
    const next = (tokens[i + 1] || '').toUpperCase();
    if (next === 'TYPE' || next === 'LIKE') {
      let name = tokens[i].replace(/^!/, '');
      const m = /^VALUE\((.*)\)$/i.exec(name);
      if (m) name = m[1];
      const p = { name: name.toLowerCase(), optional: false };
      groups[cur].push(p);
      // look ahead for OPTIONAL / DEFAULT up to the next parameter or section
      for (let j = i + 2; j < tokens.length; j++) {
        const u = tokens[j].toUpperCase();
        if (u in groups) break;
        if ((tokens[j + 1] || '').toUpperCase() === 'TYPE' || (tokens[j + 1] || '').toUpperCase() === 'LIKE') break;
        if (u === 'OPTIONAL' || u === 'DEFAULT') p.optional = true;
      }
    }
  }
  return groups;
}

function parseFile(path) {
  const src = readFileSync(path, 'utf8').split(/\r?\n/);
  const isIntf = /\.intf\.abap$/.test(path);
  let name = null; let classDoc = ''; const methods = [];
  let pub = isIntf; let doc = []; let i = 0;
  for (; i < src.length; i++) {
    const line = src[i]; const t = line.trim();
    if (!name) {
      const m = /^(CLASS|INTERFACE)\s+(\S+?)[\s.]/i.exec(t + ' ');
      if (m && (isIntf || /DEFINITION/i.test(t))) { name = m[2].toLowerCase(); classDoc = docText(doc); doc = []; continue; }
      if (t.startsWith('"!')) doc.push(t.slice(2).trim()); else if (t) doc = [];
      continue;
    }
    if (/^PUBLIC SECTION\./i.test(t)) { pub = true; doc = []; continue; }
    if (/^(PROTECTED|PRIVATE) SECTION\./i.test(t) || /^END(CLASS|INTERFACE)\./i.test(t)) break;
    if (!pub) continue;
    if (t.startsWith('"!')) { doc.push(t.slice(2).trim()); continue; }
    const m = /^(CLASS-METHODS|METHODS)\s+(.*)$/i.exec(t);
    if (m) {
      const isStatic = /^CLASS-/i.test(m[1]);
      // the statement up to its period; `METHODS: a ..., b ... .` is a chain
      let stmt = m[2];
      while (!/\.\s*(".*)?$/.test(src[i].replace(/"[^\n]*$/, '').trimEnd() + ' '.trimEnd()) && i + 1 < src.length) {
        if (/\.\s*$/.test(src[i].replace(/\s+"[^"]*$/, '').trimEnd())) break;
        i++; stmt += '\n' + src[i];
      }
      stmt = stmt.replace(/\s+"[^\n]*/g, '').trim().replace(/\.$/, '');
      const chain = stmt.startsWith(':') ? stmt.slice(1).split(/,\s*\n/) : [stmt];
      for (const one of chain) {
        const mm = /^\s*(\S+)([\s\S]*)$/.exec(one.trim());
        if (!mm) continue;
        const mname = mm[1].toLowerCase();
        if (/REDEFINITION/i.test(mm[2]) || mname === 'class_constructor') continue;
        methods.push({ name: mname, isStatic, text: docText(doc), ...parseParams(mm[2]) });
      }
      doc = [];
      continue;
    }
    if (t && !t.startsWith('"') && !t.startsWith('*')) doc = [];
  }
  return { name, classDoc, methods, path: relative(root, path).replace(/\\/g, '/') };
}

const hidden = new Set(cfg.commonParams || []);
const names = (list) => list.filter((p) => !hidden.has(p.name)).map((p) => (p.optional ? `[${p.name}]` : p.name));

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
        return { name: m.name, text: brief(m.text), instance: anyInstance && !m.isStatic,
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
      out.push({ group: g.title, name: c.name, what, path: c.path, count: methods.length, topics });
    }
  }
  const left = classes.filter((c) => !c.used).map((c) => c.name);
  if (left.length) problems.push(`in no group of .github/api-doc.json: ${left.join(', ')}`);
  return { classes: out, problems };
}

const code = (list) => list.map((n) => `\`${n}\``).join(', ');
const slug = (s) => s.toLowerCase().replace(/[^a-z0-9]+/g, '-').replace(/^-|-$/g, '');

function markdown(classes) {
  const out = [`# ${cfg.title}`, '', ...cfg.intro.flatMap((p) => [p, '']), '## How to read this', ''];
  out.push('- One section per class, one row per public method, in the order of the source.');
  out.push('- **In** are the importing and changing parameters, **Out** the exporting, changing and returning ones. `[name]` is optional.');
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
  }
  return out.join('\n');
}

const h = (s) => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;');
// `code` and [text](url) of the config texts
const inline = (s) => h(s).replace(/`([^`]+)`/g, '<code>$1</code>').replace(/\*\*([^*]+)\*\*/g, '<b>$1</b>')
  .replace(/\[([^\]]+)\]\(([^)]+)\)/g, '<a href="$2">$1</a>');

function html(classes) {
  const total = classes.reduce((a, c) => a + c.count, 0);
  const params = (list) => list.map((n) => `<code>${h(n)}</code>`).join(' ');
  const nav = []; let last = null;
  for (const c of classes) {
    if (c.group !== last) { nav.push(`<h4>${h(c.group)}</h4>`); last = c.group; }
    nav.push(`<a href="#${c.name}">${h(c.name.replace(cfg.navStrip || '', ''))}<span>${c.count}</span></a>`);
    if (c.topics.length > 1) for (const t of c.topics) nav.push(`<a class="sub" href="#${slug(`${c.name} ${t.title}`)}">${h(t.title)}<span>${t.methods.length}</span></a>`);
  }
  const body = [];
  for (const c of classes) {
    body.push(`<section class="class" id="${c.name}"><h2>${h(c.name)}</h2>`);
    body.push(`<p class="what">${inline(c.what)}. <a href="${cfg.repository}/blob/main/${c.path}">Source</a></p>`);
    for (const t of c.topics) {
      body.push(`<div class="topic"${t.title ? ` id="${slug(`${c.name} ${t.title}`)}"` : ''}>`);
      if (t.title) body.push(`<h3>${h(t.title)}</h3>`);
      body.push('<table><thead><tr><th>Method</th><th>What it does</th><th>In</th><th>Out</th></tr></thead><tbody>');
      for (const m of t.methods) {
        body.push(`<tr data-s="${h(`${m.name} ${m.text}`.toLowerCase())}"><td><code class="m">${h(m.name)}</code>${m.instance ? ' <i>instance</i>' : ''}</td><td>${h(m.text)}</td><td>${params(m.ins)}</td><td>${params(m.outs)}</td></tr>`);
      }
      body.push('</tbody></table></div>');
    }
    body.push('</section>');
  }
  const notes = ['<b>In</b> are the importing and changing parameters, <b>Out</b> the exporting, changing and returning ones. <code>[name]</code> is optional.',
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
td:nth-child(3), td:nth-child(4) { color:var(--mute); width:22%; overflow-wrap:anywhere; }
.m { color:var(--acc); font-weight:600; }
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
const rows = [...document.querySelectorAll('tbody tr')];
q.addEventListener('input', () => {
  const words = q.value.toLowerCase().split(/\\s+/).filter(Boolean);
  let hit = 0;
  for (const r of rows) { const ok = words.every((w) => r.dataset.s.includes(w)); r.hidden = !ok; if (ok) hit++; }
  for (const t of document.querySelectorAll('.topic')) t.hidden = !t.querySelector('tbody tr:not([hidden])');
  for (const s of document.querySelectorAll('section.class')) s.hidden = !s.querySelector('tbody tr:not([hidden])');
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
  console.log(`${arg('--html')}/index.html written (${classes.length} classes, ${total} methods).`);
} else {
  writeFileSync(target, text);
  console.log(`API.md written (${classes.length} classes, ${total} methods).`);
}
