#!/usr/bin/env node
// Generic top-level function block extractor for S7 module splitting.
//
// Usage:
//   node tools/s7-split/split_module.js <repoRoot> <targetRelPath> <nameRegex> [optionsJson]
//
// optionsJson fields (all optional):
//   sourceRelPath : source file (default "src/s7.c")
//   tag           : module description string for header comment
//   headerName    : shared header to hold prototypes (default "<targetBase>.h")
//   includes      : array of extra #include lines for target TU
//   xmakeAnchor   : exact add_files line in xmake.lua after which to register target (default: after s7.c)
//   replaceWithComment : whether to leave "/* name moved to ... */" comments (default true)
//   dryRun        : do not write files (default false)
//
// What it does:
//   1. Scans top-level C function definitions in sourceRelPath (handles multi-line signatures,
//      static/Inline/no_return prefixes, and nested preprocessor branches around the definition).
//   2. Moves matching function bodies into targetRelPath (strips leading `static` so other TUs link).
//   3. Writes/updates a small module header declaring the moved non-static functions.
//   4. Adds `#include "<headerName>"` to the source file if missing, and removes stale static prototypes.
//   5. Registers targetRelPath in xmake.lua with {languages = "c11"} after xmakeAnchor.
//
// After running this script, run `node tools/s7-split/check_tu.js <repoRoot> <files...>` to resolve
// any cross-TU implicit declarations, then `xmake config --yes && xmake b -y goldfish`.

const fs = require('fs');
const path = require('path');
const { execFileSync } = require('child_process');

const repoRoot = process.argv[2];
const targetRelPath = process.argv[3];
const nameRe = new RegExp(process.argv[4]);
const opts = process.argv[5] ? JSON.parse(process.argv[5]) : {};

const sourceRelPath = opts.sourceRelPath || 'src/s7.c';
const targetBase = path.basename(targetRelPath, '.c');
const tag = opts.tag || targetBase;
const headerName = opts.headerName || (targetBase + '.h');
const replaceWithComment = opts.replaceWithComment !== false;
const dryRun = !!opts.dryRun;

function findFunctionBlocks(text) {
  const L = text.split(/\r?\n/);
  const blocks = [];
  for (let i = 0; i < L.length; i++) {
    const l = L[i];
    if (!/^[A-Za-z_]/.test(l)) continue;
    if (/^(typedef|struct|enum|union|#)\b/.test(l)) continue;
    // must contain '(' and look like a function signature (not a function pointer global or macro)
    if (!l.includes('(') || l.includes('(*')) continue;
    // find opening brace within next 15 lines before any ';'
    let openLine = -1;
    let foundSemi = false;
    for (let j = i; j < Math.min(i + 15, L.length); j++) {
      const raw = L[j];
      // strip comments crudely for brace/semicolon detection
      const s = raw.replace(/\/\*.*?\*\//g, ' ').replace(/\/\/.*$/, '').replace(/"([^"\\]|\\.)*"/g, '""');
      if (s.includes('{')) { openLine = j; break; }
      if (s.includes(';')) { foundSemi = true; break; }
    }
    if (openLine < 0 || foundSemi) continue;
    // brace-match (skip strings, char literals, comments, line comments)
    let d = 0, en = -1, inBlockComment = false;
    for (let j = i; j < L.length; j++) {
      const line = L[j];
      let clean = '';
      for (let k = 0; k < line.length; k++) {
        if (inBlockComment) {
          if (line[k] === '*' && line[k + 1] === '/') { inBlockComment = false; k++; }
          continue;
        }
        if (line[k] === '/' && line[k + 1] === '*') { inBlockComment = true; k++; continue; }
        if (line[k] === '/' && line[k + 1] === '/') break;
        if (line[k] === '"' || line[k] === "'") {
          const q = line[k]; k++;
          while (k < line.length && line[k] !== q) { if (line[k] === '\\') k++; k++; }
          continue;
        }
        clean += line[k];
      }
      for (const c of clean) { if (c === '{') d++; else if (c === '}') d--; }
      if (d === 0 && openLine <= j) { en = j; break; }
    }
    if (en < 0) continue;
    // Extract function name: last identifier before '(' in signature
    const sigLines = L.slice(i, openLine).filter(x => !x.trim().startsWith('#')).join(' ').replace(/\/\*[\s\S]*?\*\//g, ' ');
    const braceIdx = sigLines.indexOf('{');
    const sig = (braceIdx >= 0 ? sigLines.slice(0, braceIdx) : sigLines).replace(/\s+/g, ' ').trim();
    const parenPos = sig.lastIndexOf('(');
    if (parenPos < 0) { i = en; continue; }
    // find identifier before the matching close paren from start
    const firstOpen = sig.indexOf('(');
    const m = sig.slice(0, firstOpen).trim().match(/([A-Za-z_]\w*)\s*$/);
    if (!m) { i = en; continue; }
    const name = m[1];
    if (['if', 'while', 'for', 'switch', 'return', 'sizeof'].includes(name)) { i = en; continue; }
    const isStatic = /^static\b/.test(sig);
    const proto = sig.replace(/^static\s+/, '').replace(/^Inline\s+/, 'inline ').replace(/\s+/g, ' ').trim() + ';';
    blocks.push({ start: i, end: en, name, isStatic, proto, text: L.slice(i, en + 1).join('\n') });
    i = en;
  }
  return blocks;
}

const srcPath = path.join(repoRoot, sourceRelPath);
const srcLines = fs.readFileSync(srcPath, 'utf8').split(/\r?\n/);
const allBlocks = findFunctionBlocks(fs.readFileSync(srcPath, 'utf8').replace(/\r\n/g, '\n'));
const matched = allBlocks.filter(b => nameRe.test(b.name));

if (matched.length === 0) {
  console.error('No functions matched regex:', nameRe.toString(), 'in', sourceRelPath);
  process.exit(1);
}
// Check uniqueness of names (avoid duplicate top-level definitions under different #ifdefs unless intentional)
const names = matched.map(b => b.name);
const dupNames = names.filter((n, i) => names.indexOf(n) !== i);
if (dupNames.length) {
  console.error('Duplicate top-level definitions matched (check #if branches):', [...new Set(dupNames)].join(', '));
  process.exit(2);
}

const targetNames = new Set(names);
console.log(`Matched ${matched.length} functions, total lines: ${matched.reduce((s, b) => s + (b.end - b.start + 1), 0)}`);
matched.forEach(b => console.log('  ' + b.name + (b.isStatic ? ' (was static)' : '') + ' [' + (b.start + 1) + '-' + (b.end + 1) + ']'));

if (dryRun) process.exit(0);

// Build target TU
const includes = opts.includes || [
  's7_internal.h',
  's7_scheme_base.h',
  's7_scheme_inexact.h',
  's7_scheme_complex.h',
  's7_scheme_char.h',
  's7_scheme_cxr.h',
  's7_scheme_format.h',
  's7_scheme_let.h',
  's7_scheme_read.h',
  's7_scheme_write.h',
  's7_scheme_symbol.h',
  's7_scheme_predicate.h',
  's7_liii_bitwise.h',
  's7_liii_list.h',
  's7_liii_string.h',
  's7_liii_vector.h',
  's7_liii_hash_table.h',
  's7_liii_tree.h',
];
const guard = headerName.toUpperCase().replace(/[^A-Z0-9]/g, '_');

const headerContent = `/* ${headerName} - internal declarations for ${targetBase} (extracted from ${path.basename(sourceRelPath)})

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef ${guard}
#define ${guard}

#include "s7_internal.h"

#ifdef __cplusplus
extern "C" {
#endif

${matched.map(b => b.proto).join('\n')}

#ifdef __cplusplus
}
#endif

#endif /* ${guard} */
`;

const migratedBody = matched.map(b => {
  let t = b.text;
  if (b.isStatic) t = t.replace(/^static\s+/, '');
  return t;
}).join('\n\n');

const targetContent = `/* ${targetBase}.c - ${tag}

 * derived from s7, a Scheme interpreter
 * SPDX-License-Identifier: 0BSD
 */

#ifndef _GNU_SOURCE
#define _GNU_SOURCE
#endif

${includes.map(x => `#include "${x}"`).join('\n')}
#include "${headerName}"

${migratedBody}
`;

// Remove matched blocks from source bottom-up
let outLines = srcLines.slice();
for (const b of [...matched].sort((a, b) => b.start - a.start)) {
  const repl = replaceWithComment ? [`/* ${b.name} moved to ${targetRelPath} */`] : [];
  outLines.splice(b.start, b.end - b.start + 1, ...repl);
}
// Remove stale `static ... name(...);` forward declarations in source (now non-static in header)
outLines = outLines.filter(l => {
  if (/^\s*static\b/.test(l) && l.trim().endsWith(';')) {
    const m = l.match(/\b([A-Za-z_]\w*)\s*\(/);
    if (m && targetNames.has(m[1])) return false;
  }
  return true;
});

let srcText = outLines.join('\n');
// Ensure source includes headerName so non-static prototypes are visible (prevents implicit decl + signature drift)
if (!srcText.includes(`#include "${headerName}"`)) {
  const anchor = `#include "${opts.anchorInclude || 's7_optimizer.h'}"`;
  if (srcText.includes(anchor)) srcText = srcText.replace(anchor, `${anchor}\n#include "${headerName}"`);
  else {
    // insert after last #include in first 600 lines
    const lines = srcText.split('\n');
    let lastInc = 0;
    for (let i = 0; i < Math.min(600, lines.length); i++) if (lines[i].startsWith('#include ')) lastInc = i;
    lines.splice(lastInc + 1, 0, `#include "${headerName}"`);
    srcText = lines.join('\n');
  }
}

fs.writeFileSync(path.join(repoRoot, headerName.startsWith('src/') ? headerName : path.join('src', headerName)), headerContent);
fs.writeFileSync(path.join(repoRoot, targetRelPath), targetContent);
fs.writeFileSync(srcPath, srcText);

// Register in xmake.lua
const xmakePath = path.join(repoRoot, 'xmake.lua');
let xmakeTxt = fs.readFileSync(xmakePath, 'utf8');
const bareTarget = targetRelPath.replace(/^src\//, '').replace(/\.c$/, '');
if (!xmakeTxt.includes(`src/${bareTarget}.c`)) {
  const anchor = opts.xmakeAnchor || '    add_files ("src/s7.c", {languages = "c11"})';
  const line = `    add_files ("src/${bareTarget}.c", {languages = "c11"})`;
  if (!xmakeTxt.includes(anchor)) throw new Error('xmake anchor not found: ' + anchor);
  xmakeTxt = xmakeTxt.replace(anchor, anchor + '\n' + line);
  fs.writeFileSync(xmakePath, xmakeTxt);
}

console.log(`Wrote ${targetRelPath} and src/${headerName}, updated ${sourceRelPath} and xmake.lua`);
