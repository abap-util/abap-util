#!/usr/bin/env node
// vendor-mirror - copies ajson and S-RTTI from the mirror repositories into
// src/00/01 and src/00/02, under this catalog's names.
//
//   node .github/scripts/vendor-mirror.mjs                  clone the mirrors, write the copy
//   node .github/scripts/vendor-mirror.mjs --check          clone, compare, write nothing
//   node .github/scripts/vendor-mirror.mjs <dir> [<dir>]    the same from local checkouts,
//                                                           in the order of the config
//
// What is copied, and under which name, is .github/vendor-mirror.json:
//
//   prefix, segment  every name is <prefix>_cl_<segment>_..., <prefix>_if_<segment>_...
//                    or <prefix>_cx_<segment>_... (zabaputil_cl_util_ajs)
//   maxLength        the longest name allowed - 30, see "Naming" in AGENTS.md
//   mirrors          [{ repo, target, names: { mirror_name: catalog_name } }]
//
// The mirrors (abap-util/mirror-ajson, abap-util/mirror-srtti) rename their
// upstream to zabaputil_ and apply their local patches; their names
// (zabaputil_cl_ajson, zabaputil_cl_srt_typedescr) stay there. This table is
// the only place where they become catalog names: every consumer takes ajson
// and S-RTTI from this repository, like every other class, and renames them
// with the same prefix swap (zabaputil_cl_util_ajs -> z2ui5_cl_ui5_ajs). The
// names are a table, not a pattern: a pattern cannot keep every name within
// maxLength.
//
// Every object of a mirror has to be in names - one the mirror adds fails the
// run until somebody names it. A file that still names a mirror object
// afterwards fails it too.

import { readdirSync, readFileSync, writeFileSync, rmSync, existsSync, mkdirSync, mkdtempSync } from "node:fs";
import { join } from "node:path";
import { tmpdir } from "node:os";
import { execFileSync } from "node:child_process";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../../", import.meta.url));
const config = JSON.parse(readFileSync(join(ROOT, ".github/vendor-mirror.json"), "utf8"));
const { prefix, segment, maxLength = 30, mirrors } = config;

const args = process.argv.slice(2);
const check = args.includes("--check");
let sources = args.filter((a) => a !== "--check");
if (sources.length === 0) {
  const tmp = mkdtempSync(join(tmpdir(), "vendor-mirror-"));
  sources = mirrors.map((m, i) => {
    const dir = join(tmp, String(i));
    execFileSync("git", ["clone", "--quiet", "--depth", "1", `https://github.com/${m.repo}.git`, dir], { stdio: "inherit" });
    return dir;
  });
}
if (sources.length !== mirrors.length) {
  console.error(`usage: vendor-mirror.mjs [--check] [${mirrors.map((m) => `<${m.repo} checkout>`).join(" ")}]`);
  process.exit(2);
}

const problems = [];
const own = new RegExp(`^${prefix}_(cl|if|cx)_${segment}_`);
for (const [name, renamed] of mirrors.flatMap((m) => Object.entries(m.names))) {
  if (renamed.length > maxLength) problems.push(`${renamed}: ${renamed.length} characters, at most ${maxLength}`);
  if (!own.test(renamed)) problems.push(`${renamed}: not ${prefix}_(cl|if|cx)_${segment}_... (for ${name})`);
}

// every name of every mirror, longest first; the lookarounds keep a name from
// matching inside a longer one
const table = Object.fromEntries(mirrors.flatMap((m) => Object.entries(m.names)));
const keys = Object.keys(table).sort((a, b) => b.length - a.length);
const pattern = new RegExp(`(?<![A-Za-z0-9_])(${keys.join("|")})(?![A-Za-z0-9_])`, "gi");
const rename = (text) =>
  text.replace(pattern, (hit) => {
    const to = table[hit.toLowerCase()];
    return hit === hit.toUpperCase() ? to.toUpperCase() : to;
  });

const objectOf = (file) => file.split(".")[0].toLowerCase();
const output = [];

mirrors.forEach((mirror, i) => {
  const src = join(sources[i], "src");
  if (!existsSync(src)) {
    problems.push(`${sources[i]}: no src/ - is it a checkout of ${mirror.repo}?`);
    return;
  }
  const files = readdirSync(src).filter((f) => f.toLowerCase().startsWith(`${prefix}_`));
  const objects = new Set(files.map(objectOf));
  for (const o of objects) {
    if (!mirror.names[o]) problems.push(`${mirror.repo}: ${o} is new - add it to names in .github/vendor-mirror.json`);
  }
  for (const o of Object.keys(mirror.names)) {
    if (!objects.has(o)) problems.push(`${mirror.repo}: ${o} is listed but not in the mirror any more`);
  }
  const out = new Map();
  for (const f of files) {
    const o = objectOf(f);
    if (!mirror.names[o]) continue;
    const content = rename(readFileSync(join(src, f), "utf8"));
    for (const m of content.matchAll(new RegExp(`${prefix}_\\w+`, "gi"))) {
      if (!Object.values(table).includes(m[0].toLowerCase())) {
        problems.push(`${f}: still names ${m[0]} - an object missing from names`);
        break;
      }
    }
    out.set(mirror.names[o] + f.slice(o.length), content);
  }
  output.push({ target: mirror.target, files: out });
});

if (problems.length) {
  for (const p of problems) console.error(`vendor-mirror: ${p}`);
  process.exit(1);
}

let drift = 0;
for (const { target, files } of output) {
  const dir = join(ROOT, target);
  if (!existsSync(dir)) mkdirSync(dir, { recursive: true });
  const present = readdirSync(dir).filter((f) => f.startsWith("z"));
  if (check) {
    for (const f of present) {
      if (!files.has(f)) { console.error(`${target}/${f}: not in the mirror`); drift++; }
    }
    for (const [f, content] of files) {
      if (!present.includes(f)) { console.error(`${target}/${f}: missing`); drift++; }
      else if (readFileSync(join(dir, f), "utf8") !== content) { console.error(`${target}/${f}: differs from the mirror`); drift++; }
    }
    continue;
  }
  for (const f of present) rmSync(join(dir, f));
  for (const [f, content] of files) writeFileSync(join(dir, f), content);
  console.log(`vendor-mirror: ${target} - ${files.size} files`);
}

if (check) {
  if (drift) {
    console.error(`vendor-mirror: ${drift} difference(s) - run it without --check and commit; the copy is never edited by hand`);
    process.exit(1);
  }
  console.log("vendor-mirror: the copy matches the mirrors");
}
