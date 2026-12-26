#!/usr/bin/env node
// Same-machine interleaved A/B benchmark guard for S7 refactoring PRs.
//
// Usage:
//   node bench/compare_bench.js <baseline-gf> <candidate-gf> [rounds=5] [thresholdPct=5] [script1.scm ...]
//
// Runs baseline and candidate alternately in each round (round count configurable, default 5),
// parses `<label>: <seconds> sec` lines from each script, compares per-label medians, and exits
// with code 1 if any metric regresses beyond thresholdPct (default ±5%, positive = slower).

const { execFileSync } = require('child_process');
const fs = require('fs');
const path = require('path');

const baseBin = process.argv[2];
const candBin = process.argv[3];
if (!baseBin || !candBin) {
  console.error('Usage: node bench/compare_bench.js <baseline-gf> <candidate-gf> [rounds] [thresholdPct] [scripts...]');
  process.exit(2);
}
const rounds = parseInt(process.argv[4] || '5', 10);
const threshold = parseFloat(process.argv[5] || '5');
const scripts = process.argv.slice(6).length
  ? process.argv.slice(6)
  : ['bench/s7-optimizer.scm', 'bench/s7-split-bench.scm'];

const repoRoot = path.resolve(__dirname, '..');

function resolveScript(script) {
  return path.isAbsolute(script) ? script : path.join(repoRoot, script);
}

function runOnce(bin, script) {
  const out = execFileSync(bin, [resolveScript(script)], {
    cwd: repoRoot,
    encoding: 'utf8',
    timeout: 120000,
  });
  const r = {};
  for (const line of out.split(/\r?\n/)) {
    const m = line.match(/^([A-Za-z0-9_-]+)\s*:\s*([0-9.]+)\s*sec/);
    if (m) r[m[1]] = parseFloat(m[2]);
  }
  return r;
}

const samples = new Map(); // label -> {base:[], cand:[]}
function record(res, side) {
  for (const [k, v] of Object.entries(res)) {
    if (!samples.has(k)) samples.set(k, { base: [], cand: [] });
    samples.get(k)[side].push(v);
  }
}

for (let r = 0; r < rounds; r++) {
  for (const script of scripts) {
    if (!fs.existsSync(resolveScript(script))) continue;
    record(runOnce(baseBin, script), 'base');
    record(runOnce(candBin, script), 'cand');
  }
}

function median(arr) {
  const s = [...arr].sort((a, b) => a - b);
  return s[Math.floor(s.length / 2)];
}

let regressions = 0;
console.log(`label               | base med (s) | cand med (s) | delta    | status`);
console.log(`--------------------|--------------|--------------|----------|-------`);
for (const [label, s] of samples) {
  const b = median(s.base), c = median(s.cand);
  const delta = b > 0 ? ((c / b) - 1) * 100 : 0;
  const bad = delta > threshold;
  if (bad) regressions++;
  console.log(`${label.padEnd(20)}| ${b.toFixed(5).padStart(12)} | ${c.toFixed(5).padStart(12)} | ${(delta >= 0 ? '+' : '') + delta.toFixed(2).padStart(6)}% | ${bad ? 'REGRESS' : 'OK'}`);
}
if (regressions) {
  console.error(`\n${regressions} metric(s) regressed beyond +${threshold}%.`);
  process.exit(1);
}
console.log(`\nAll ${samples.size} metrics within +${threshold}% threshold.`);
