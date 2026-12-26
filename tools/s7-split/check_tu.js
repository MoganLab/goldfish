#!/usr/bin/env node
// Cross-TU declaration resolver and implicit-function-declaration checker for S7 splits.
//
// Usage:
//   node tools/s7-split/check_tu.js <repoRoot> <targetRelPath> [headerRelPath] [extraSearchRelPaths...]
//
// Iteratively runs `clang -fsyntax-only -Werror=implicit-function-declaration` on targetRelPath:
//   - functions used but undeclared: looks up their top-level definition in extraSearchRelPaths
//     (default src/s7.c) and adds prototypes to headerRelPath (exporting non-static in source file if needed).
//   - undeclared global identifiers: finds array/global definitions in extraSearchRelPaths and adds
//     `extern` declarations to headerRelPath.
//   - address-taken symbols missing declarations (reported at link time): can be listed via LINK_MISSING env var.

const fs = require('fs');
const path = require('path');
const { spawnSync } = require('child_process');

const repoRoot = process.argv[2];
const targetRelPath = process.argv[3];
const headerRelPath = process.argv[4] || null;
const extraSearch = process.argv.slice(5).length ? process.argv.slice(5) : ['src/s7.c'];
if (headerRelPath && !extraSearch.includes(headerRelPath)) extraSearch.push(headerRelPath);

function findBlocks(text) {
  const L = text.split(/\r?\n/);
  const blocks = [];
  for (let i = 0; i < L.length; i++) {
    const l = L[i];
    if (!/^[A-Za-z_]/.test(l) || l.includes('(*') || !l.includes('(')) continue;
    if (/^(if|while|for|switch|return|typedef|struct|enum|union)\b/.test(l)) continue;
    let b = -1;
    for (let j = i; j < Math.min(i + 20, L.length); j++) {
      const s = L[j].replace(/\/\*.*?\*\//g, ' ');
      if (s.includes('{')) { b = j; break; }
      if (s.includes(';')) break;
    }
    if (b < 0) continue;
    let d = 0, en = -1;
    for (let j = b; j < L.length; j++) {
      const s = L[j].replace(/\/\*[\s\S]*?\*\//g, ' ').replace(/"([^"\\]|\\.)*"/g, '""');
      for (const c of s) { if (c === '{') d++; else if (c === '}') d--; }
      if (d === 0) { en = j; break; }
    }
    if (en < 0) continue;
    const sig = L.slice(i, b).join(' ').replace(/\/\*[\s\S]*?\*\//g, ' ').split('{')[0].replace(/\s+/g, ' ').trim();
    const firstOpen = sig.indexOf('(');
    const m = sig.slice(0, firstOpen).match(/([A-Za-z_]\w*)\s*$/);
    if (!m) { i = en; continue; }
    const isStatic = /^static\b/.test(sig);
    blocks.push({ name: m[1], start: i, end: en, isStatic, proto: sig.replace(/^static\s+/, '').replace(/^Inline\s+/, 'inline ') + ';' });
    i = en;
  }
  return blocks;
}

const headerFull = headerRelPath ? path.join(repoRoot, headerRelPath) : null;
function appendToHeader(lines) {
  if (!headerFull) { console.log('  (no header) suggested declarations:\n    ' + lines.join('\n    ')); return; }
  let h = fs.readFileSync(headerFull, 'utf8');
  const idx = h.lastIndexOf('#endif');
  if (idx < 0) throw new Error('header has no trailing #endif: ' + headerRelPath);
  const insert = lines.filter(l => !h.includes(l.trim())).join('\n') + '\n';
  if (!insert.trim()) return;
  h = h.slice(0, idx) + insert + h.slice(idx);
  fs.writeFileSync(headerFull, h);
}

const baseFlags = [
  '-std=c11', '-Isrc', '-Werror=implicit-function-declaration', '-ferror-limit=0',
  '-DWITH_SYSTEM_EXTRAS=0', '-DHAVE_OVERFLOW_CHECKS=0', '-DWITH_WARNINGS', '-DWITH_R7RS=1',
  '-fsyntax-only'
];

for (let pass = 0; pass < 8; pass++) {
  const r = spawnSync('clang', [...baseFlags, targetRelPath], {
    cwd: repoRoot, encoding: 'utf8', maxBuffer: 40 * 1024 * 1024,
  });
  const errs = String(r.stderr || '').split(/\r?\n/).filter(l => l.includes('error:'));
  const undeclFuncs = [...new Set(errs.map(l => (l.match(/call to undeclared function '([A-Za-z_]\w*)'/) || [])[1]).filter(Boolean))];
  const undeclVars = [...new Set(errs.map(l => (l.match(/use of undeclared identifier '([A-Za-z_]\w*)'/) || [])[1]).filter(Boolean))];
  const otherErrs = errs.filter(l => !l.includes('undeclared'));

  if (!undeclFuncs.length && !undeclVars.length) {
    console.log(`${targetRelPath}: clang pass ${pass} clean of implicit declarations (${otherErrs.length} other clang/MSVC-specific errors)`);
    if (otherErrs.length && process.env.VERBOSE_CLANG) console.log(otherErrs.slice(0, 20).join('\n'));
    process.exit(0);
  }

  console.log(`${targetRelPath} pass ${pass}: undecl funcs=${undeclFuncs.length} vars=${undeclVars.length}`);
  const newDecls = [];
  const s7cPath = path.join(repoRoot, 'src/s7.c');
  let s7cLines = fs.readFileSync(s7cPath, 'utf8').split('\n');
  let s7cChanged = false;

  for (const fn of undeclFuncs) {
    let found = false;
    for (const rel of extraSearch) {
      const p = path.join(repoRoot, rel);
      if (!fs.existsSync(p)) continue;
      const blocks = findBlocks(fs.readFileSync(p, 'utf8'));
      const b = blocks.find(x => x.name === fn);
      if (b) {
        newDecls.push(b.proto);
        if (b.isStatic) {
          // un-static the definition in its source file
          const lines = fs.readFileSync(p, 'utf8').split('\n');
          lines[b.start] = lines[b.start].replace(/^static\s+/, '');
          fs.writeFileSync(p, lines.join('\n'));
          // also un-static forward prototypes of fn in that file
          const l2 = lines.map(l => (/^static\b/.test(l) && l.trim().endsWith(';') && l.includes(fn + '(')) ? l.replace(/^static\s+/, '') : l);
          fs.writeFileSync(p, l2.join('\n'));
        }
        found = true;
        break;
      }
    }
    if (!found) console.log('  WARN: definition not found for function ' + fn);
  }

  for (const v of undeclVars) {
    const L = s7cLines;
    const pat = new RegExp('^(?:extern\\s+)?([A-Za-z_]\\w*(?:\\s*\\*)*\\s+)' + v + '(\\s*\\[[^;]*\\])?\\s*(?:=|;)');
    let foundDecl = null;
    for (let i = 0; i < L.length; i++) {
      const line = L[i];
      if (line.startsWith('static') || line.startsWith('#') || line.includes('(')) continue;
      const m = line.match(pat);
      if (m) { foundDecl = 'extern ' + m[1] + v + (m[2] || '') + ';'; break; }
      // multi-line global decl like `s7_pointer\n  a, b, c;`
      if (line.includes(', ' + v + ',') || line.includes(', ' + v + ';')) {
        let j = i;
        while (j > 0 && !/^[A-Za-z_]/.test(L[j])) j--;
        const declLine = L.slice(j, i + 1).join(' ').replace(/\s+/g, ' ');
        const tm = declLine.match(/^([A-Za-z_]\w*\s+\**)\s*[^;=]+;/);
        if (tm) foundDecl = 'extern ' + tm[1] + v + ';';
      }
    }
    if (foundDecl) newDecls.push(foundDecl);
    else console.log('  WARN: global declaration not found for ' + v);
  }

  if (!newDecls.length) { console.log('  no automatic declarations generated; stopping.'); break; }
  appendToHeader(newDecls);
}

console.log(`${targetRelPath}: finished iterative passes (run script again if more symbols remain)`);
