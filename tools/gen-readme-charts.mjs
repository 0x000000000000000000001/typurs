#!/usr/bin/env node
// Render paired benchmark medians and stamp the local README references.
import assert from "node:assert/strict";
import { followUps } from "../bench/follow-ups.mjs";
import { createHash } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const README_PATH = join(ROOT, "README.md");
const RESULTS_DIR = join(ROOT, "bench/results/current");
const OUT_DIR = join(ROOT, "docs/assets");
const checkOnly = process.argv.includes("--check");
if (!checkOnly) mkdirSync(OUT_DIR, { recursive: true });

const read = name => JSON.parse(readFileSync(join(RESULTS_DIR, "..", name + ".json"), "utf8"));
const readOptional = name => {
  const path = join(RESULTS_DIR, "..", name + ".json");
  return existsSync(path) ? JSON.parse(readFileSync(path, "utf8")) : null;
};
const baseline = read("current/emit-500");
const inputs = [
  ["emit-500", "500 independent modules", "Synthetic · Check + emit JavaScript", true],
  ["filtered-512", "512 fields", "Synthetic · Conditional key filter", true],
  ["indexed-96", "96 records", "Synthetic · Indexed reads", true],
  ["mapped-2500", "2,500 mapped properties", "Synthetic · Mapped type check", true],
  ["chain-35", "35 linked modules", "Check a dependency chain", true],
  ["upstream-enums", "35 enum modules", "Check + emit JS and declarations", true],
  ["single-20000", "1 file, 20,000 points", "Check a single file", true],
  ["modules-100", "100 independent modules", "Check only"],
  ["modules-500", "500 independent modules", "Check only"],
  ["single-1000", "1 file, 1,000 points", "Check a single file"],
  ["single-5000", "1 file, 5,000 points", "Check a single file"],
];

function median(series) {
  const values = [...series.samplesMs].sort((a, b) => a - b);
  const mid = Math.floor(values.length / 2);
  const value = values.length % 2 ? values[mid] : (values[mid - 1] + values[mid]) / 2;
  assert.ok(Number.isFinite(value) && value > 0 && value === series.medianMs, "Invalid timing data");
  return value;
}

// A and B are separate series. Neither averages across workloads or
// compares one tool's best result with the other tool's worst result.
function workload(file, label, action, repeat, pkg) {
  const reports = [read(file)];
  if (repeat) reports.push(read(file + "-repeat"));
  const measure = report => {
    for (const key of ["revision", "host", "binaries"]) assert.deepEqual(report[key], baseline[key], file);
    const data = pkg ? report.packages.find(p => p.name === pkg) : report.minimal ?? report;
    const typurs = median(data.typurs);
    const tsc = median(data.tsc);
    const input = data.sha256 ?? data.inputSha256 ?? data.dependencySha256;
    assert.ok(input && data.typurs.samplesMs.length === report.rounds && data.tsc.samplesMs.length === report.rounds, file);
    return { input, typurs, tsc, ratio: typurs / tsc, saving: 100 * (1 - typurs / tsc) };
  };
  const series = reports.map(measure);
  if (repeat) {
    for (const key of ["sources", "command", "rounds"]) assert.deepEqual(reports[0][key], reports[1][key], file);
    assert.equal(series[0].input, series[1].input, file);
  }
  const extra = file === "current/emit-500" ? "emit" : pkg ? "npm" : null;
  const samples = extra ? series.concat(followUps.map(pair => measure(pair[extra].report))) : series;
  assert.ok(samples.every(s => s.input === series[0].input), file);
  return { label, action, series, samples, rounds: reports[0].rounds,
    minSaving: Math.min(...series.map(s => s.saving)) };
}

const minimal = [
  ...inputs.map(([file, ...rest]) => workload("current/" + file, ...rest)),
  ...read("npm-sources").packages.map(p =>
    workload("npm-sources", p.name, "npm · Check + emit JS and declarations", true, p.name)),
].sort((a, b) => b.minSaving - a.minSaving);
const projects = [
  workload("credo-web", "Credo Web", "Check + emit JS and declarations", true),
  workload("credo-check", "Credo", "Check the full project", true),
];
function medianList(values, expected, label) {
  const sorted = [...values].sort((a, b) => a - b);
  const mid = Math.floor(sorted.length / 2);
  const value = sorted.length % 2 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2;
  assert.ok(Number.isFinite(value) && value > 0 && Math.abs(value - expected) < 0.015, `Invalid median for ${label}`);
  return expected;
}
const realProjects = ["real-projects-tier1", "real-projects-tier2", "real-projects-tier3"]
  .map(readOptional)
  .filter(report => report &&
    report.binaries?.typurs?.sha256 === baseline.binaries.typurs &&
    report.binaries?.tsc?.sha256 === baseline.binaries.tsc)
  .flatMap(report => (report.projects ?? []).filter(p =>
    p.exactDiagnosticParity === true &&
    p.results?.typurs?.medianWallMs > 0 &&
    p.results?.tsc?.medianWallMs > 0)
    .map(p => {
      const typurs = medianList(p.results.typurs.samplesWallMs, p.results.typurs.medianWallMs, p.name);
      const tsc = medianList(p.results.tsc.samplesWallMs, p.results.tsc.medianWallMs, p.name);
      const ratio = typurs / tsc;
      const diags = `${p.results.typurs.diagnosticCount}/${p.results.tsc.diagnosticCount}`;
      return {
        label: p.name,
        action: `Tier ${p.tier} · Check only · Exact parity (${diags})`,
        series: [{ typurs, tsc, ratio, saving: 100 * (1 - ratio) }],
        rounds: p.results.typurs.samplesWallMs.length,
        ratio,
      };
    }))
  .sort((a, b) => a.ratio - b.ratio);
const repeated = minimal.filter(d => d.series.length === 2);
const wins = repeated.filter(d => d.minSaving > 0);
assert.ok(repeated.every(d => d.rounds === baseline.rounds));
const machine = baseline.host.at(-1);
const esc = s => String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
const percent = n => (n < 0 ? "−" : "") + (Math.abs(n) < 0.05 && n !== 0 ? "<0.1" : Math.abs(n).toFixed(1)) + "%";
const CHARTS = [{ id: "bench-gains", draw: highlights }, { id: "bench-ratio-ts7", draw: comparison }];

const themes = {
  light: {
    bg: "#ffffff", ink: "#142434", dim: "#506376", line: "#dce4ec", band: "#f2f6fa",
    gain: "#00705b", near: "#3a9a1c", loss: "#a34a14",
  },
  dark: {
    bg: "#0d1117", ink: "#f0f6fc", dim: "#a3b4c6", line: "#2b3847", band: "#161f2b",
    gain: "#51dbb3", near: "#7ae038", loss: "#ffb17a",
  },
};

function canvas(mode, title, description, height) {
  const c = themes[mode];
  const out = [`<svg xmlns="http://www.w3.org/2000/svg" width="920" height="${height}" viewBox="0 0 920 ${height}" role="img" aria-labelledby="title description">`,
    `<title id="title">${esc(title)}</title><desc id="description">${esc(description)}</desc>`,
    `<rect x="1" y="1" width="918" height="${height - 2}" rx="16" stroke="${c.line}" fill="${c.bg}"/>`];
  function text(x, y, label, size = 14, color = c.dim, weight = 500, anchor = "start", numbers = false) {
    const font = numbers ? "ui-monospace, SFMono-Regular, Menlo, monospace" : "-apple-system, BlinkMacSystemFont, Segoe UI, sans-serif";
    out.push(`<text x="${x}" y="${y}" text-anchor="${anchor}" font-family="${font}" font-size="${size}" font-weight="${weight}" fill="${color}">${esc(label)}</text>`);
  }
  function rect(x, y, width, height, fill, radius = 0) {
    out.push(`<rect x="${x}" y="${y}" width="${width}" height="${height}" rx="${radius}" fill="${fill}"/>`);
  }
  return { c, text, rect, finish: () => [...out, "</svg>", ""].join("\n") };
}

function highlights(mode) {
  const title = "Median time saved vs TypeScript 7";
  const values = wins.flatMap(d => d.samples.map(s => s.saving));
  const scale = 52 / Math.max(1, ...values.map(Math.abs));
  const column = 57, start = 350;
  const step = 100 + Math.ceil(Math.max(0, ...values.map(n => -n)) * scale);
  const height = 160 + Math.max(1, wins.length) * step;
  const desc = wins.map(d => d.label + ", " + d.action + ", " + d.samples.map(s => percent(s.saving)).join(", ")).join(". ");
  const { c, text, rect, finish } = canvas(mode, title, desc, height);
  text(27, 38, title, 24, c.ink, 700);
  text(891, 36, "typurs  ·  PureScript via purust", 16, c.dim, 600, "end");
  text(27, 64, `Lower median in both original series on ${wins.length} of ${repeated.length} repeated workloads with minimal libraries`, 15);
  text(27, 98, "Workload", 14, c.dim, 600);
  const labels = ["A", "B", ...followUps.map(r => String(r.index))];
  labels.forEach((label, i) => text(start + i * column, 98, label, 14, c.dim, 600, "middle"));
  // Separate the main pair and the two batches of four follow-ups.
  for (const boundary of [2, 6]) rect(start + column * (boundary - 0.5), 83, 1, height - 132, c.line);
  wins.forEach((d, row) => {
    const y = 181 + row * step;
    const faster = d.samples.filter(s => s.saving > 0).length;
    text(27, y - 41, d.label, 18, c.ink, 650);
    text(27, y - 19, d.action, 14);
    text(27, y + 9, `Faster in ${faster} of ${d.samples.length} series`, 16, c.gain, 650);
    rect(start - column / 2, y, labels.length * column, 1, c.line);
    d.samples.forEach((s, i) => {
      const x = start + i * column;
      const h = Math.abs(s.saving) * scale, gain = s.saving > 0;
      const color = gain ? c.gain : s.ratio < 2 ? c.near : c.loss;
      rect(x - 16, gain ? y - h : y + 1, 32, h, color, 3);
      text(x, gain ? y - h - 7 : y + h + 16, percent(s.saving), 13, color, 650, "middle", true);
    });
  });
  if (!wins.length) text(27, 142, "No workload had a lower median in both series.", 16, c.ink);
  rect(27, height - 44, 864, 1, c.line);
  text(27, height - 17, `${machine}    ·    ${baseline.rounds} fresh processes per compiler per series    ·    A and B are the original runs    ·    Negative values favor TS7`, 14);
  return finish();
}
function comparison(mode) {
  const title = "Median time by workload";
  const extraSection = realProjects.length > 0 ? 46 : 0;
  const height = 265 + extraSection + 49 * (minimal.length + projects.length + realProjects.length);
  const desc = "Each series shows milliseconds for typurs and TypeScript 7, followed by their ratio. Values below 1× favor typurs.";
  const { c, text, rect, finish } = canvas(mode, title, desc, height);
  text(27, 38, title, 24, c.ink, 700);
  text(27, 65, "Time in ms    ·    Ratios below 1× favor typurs    ·    A dash indicates a single series", 15);
  for (const [i, name] of ["Series A", "Series B"].entries()) {
    const x = 340 + 283 * i;
    text(x + 131, 98, name, 16, c.ink, 650, "middle");
    rect(x, 109, 266, 1, c.line);
    for (const [index, label] of ["typurs", "TS7", "Ratio"].entries()) {
      text(x + [83, 171, 260][index], 130, label, 14, c.dim, 600, "end");
    }
  }
  let y = 132;
  function section(label, rows) {
    rect(17, y + 10, 886, 32, c.band, 5);
    text(27, y + 31, label, 15, c.ink, 650);
    y += 46;
    for (const row of rows) {
      text(27, y + 19, row.label, 16, c.ink, 600);
      text(27, y + 37, row.action, 13);
      for (let i = 0; i < 2; i++) {
        const s = row.series[i];
        const start = 340 + 283 * i;
        if (!s) {
          text(start + 131, y + 30, "-", 16, c.dim, 500, "middle");
          continue;
        }
        const rounded = +s.ratio.toFixed(2);
        const color = rounded < 1 ? c.gain : rounded < 2 ? c.near : c.loss;
        text(start + 83, y + 30, s.typurs.toFixed(2), 15, c.ink, 600, "end", true);
        text(start + 171, y + 30, s.tsc.toFixed(2), 15, c.dim, 500, "end", true);
        text(start + 260, y + 30, rounded.toFixed(2) + "×", 15, color, 700, "end", true);
      }
      y += 49;
      rect(27, y, 864, 1, c.line);
    }
  }
  section("Minimal libraries", minimal);
  section("Installed dependencies and default libraries", projects);
  if (realProjects.length > 0) section("Real-world pure TypeScript repositories (exact parity)", realProjects);
  const realNote = realProjects.length > 0 ? `    ·    Real-world repos: ${realProjects[0].rounds} runs after 1 warm-up` : "";
  text(27, height - 14, `${machine}    ·    ${baseline.rounds} runs per tool per series, except Credo (${projects[1].rounds})${realNote}`, 14);
  return finish();
}

const EXTERNAL_URL = /^(?:[a-z][a-z0-9+.-]*:|\/\/)/i;

function stampSvgReferences(markdown, readmePath, renderedSvgs) {
  const baseDir = dirname(readmePath);
  const hashCache = new Map();

  const sha8For = (absPath) => {
    if (hashCache.has(absPath)) return hashCache.get(absPath);
    const data = renderedSvgs.get(absPath);
    if (data === undefined) return null;
    const sha8 = createHash("sha256").update(data).digest("hex").slice(0, 8);
    hashCache.set(absPath, sha8);
    return sha8;
  };

  const stampUrl = (rawUrl) => {
    if (!rawUrl || EXTERNAL_URL.test(rawUrl)) return rawUrl;
    const hashIdx = rawUrl.indexOf("#");
    const beforeHash = hashIdx >= 0 ? rawUrl.slice(0, hashIdx) : rawUrl;
    const hashPart = hashIdx >= 0 ? rawUrl.slice(hashIdx) : "";
    const queryIdx = beforeHash.indexOf("?");
    const cleanPath = queryIdx >= 0 ? beforeHash.slice(0, queryIdx) : beforeHash;
    const queryPart = queryIdx >= 0 ? beforeHash.slice(queryIdx + 1) : "";
    if (!/\.svg$/i.test(cleanPath)) return rawUrl;
    let decodedPath;
    try {
      decodedPath = decodeURIComponent(cleanPath);
    } catch {
      return rawUrl;
    }
    const absPath = decodedPath.startsWith("/") ? join(ROOT, decodedPath.slice(1)) : resolve(baseDir, decodedPath);
    const sha8 = sha8For(absPath);
    if (!sha8) return rawUrl;
    const params = queryPart ? queryPart.split("&").filter((p) => p && !p.startsWith("v=")) : [];
    params.push(`v=${sha8}`);
    return `${cleanPath}?${params.join("&")}${hashPart}`;
  };

  const stampHtmlAttr = (tag, attrRe, isSrcset) =>
    tag.replace(attrRe, (full, prefix, quote, value) => {
      if (isSrcset) {
        const updated = value
          .split(",")
          .map((entry) =>
            entry.replace(/^(\s*)(\S+)([\s\S]*)$/, (_, lead, url, rest) => `${lead}${stampUrl(url)}${rest}`),
          )
          .join(",");
        return `${prefix}${quote}${updated}${quote}`;
      }
      return `${prefix}${quote}${stampUrl(value)}${quote}`;
    });

  const stampProse = (text) =>
    text
      .replace(/<source\b[^>]*>/gi, (tag) => stampHtmlAttr(tag, /(\bsrcset\s*=\s*)(["'])([^"']+)\2/gi, true))
      .replace(/<img\b[^>]*>/gi, (tag) => stampHtmlAttr(tag, /(\bsrc\s*=\s*)(["'])([^"']+)\2/gi, false))
      .replace(
        /(!\[[^\]]*\]\(\s*)(<)?([^)\s>]+)(>?)((?:\s+(?:"[^"]*"|'[^']*'))?\s*\))/g,
        (full, pre, open, url, close, post) => {
          const next = stampUrl(url);
          return next === url ? full : `${pre}${open || ""}${next}${close || ""}${post}`;
        },
      );

  const codePattern = /(^[ \t]*(`{3,}|~{3,})[^\n]*\n[\s\S]*?^[ \t]*\2[ \t]*(?:\n|$)|(`+)[^\n`]*?\3)/gm;
  let result = "";
  let lastIndex = 0;
  for (const match of markdown.matchAll(codePattern)) {
    result += stampProse(markdown.slice(lastIndex, match.index)) + match[0];
    lastIndex = match.index + match[0].length;
  }
  result += stampProse(markdown.slice(lastIndex));
  assert.equal(hashCache.size, renderedSvgs.size, "README must reference both themes of each chart");
  return result;
}

const renderedSvgs = new Map();
const staleSvgs = [];
for (const chart of CHARTS) {
  for (const mode of ["dark", "light"]) {
    const fileName = `${chart.id}-${mode}.svg`;
    const outPath = join(OUT_DIR, fileName);
    const rendered = chart.draw(mode);
    renderedSvgs.set(resolve(outPath), rendered);
    if (checkOnly) {
      const current = existsSync(outPath) ? readFileSync(outPath, "utf8") : "";
      if (current !== rendered) staleSvgs.push(fileName);
    } else {
      const current = existsSync(outPath) ? readFileSync(outPath, "utf8") : null;
      if (current !== rendered) writeFileSync(outPath, rendered);
    }
  }
}

const currentReadme = readFileSync(README_PATH, "utf8");
const stampedReadme = stampSvgReferences(currentReadme, README_PATH, renderedSvgs);
if (checkOnly) {
  const readmeDrifted = stampedReadme !== currentReadme;
  if (staleSvgs.length > 0 || readmeDrifted) {
    if (staleSvgs.length > 0) {
      console.error(`README chart SVG drift detected (${staleSvgs.join(", ")}); run node tools/gen-readme-charts.mjs`);
    }
    if (readmeDrifted) {
      console.error("README.md SVG cache-busting query params (?v=<sha8>) are out of sync; run node tools/gen-readme-charts.mjs");
    }
    process.exit(1);
  }
  console.log(`README charts: ${CHARTS.length * 2} SVGs and README.md cache-busting refs up to date.`);
} else {
  if (stampedReadme !== currentReadme) writeFileSync(README_PATH, stampedReadme);
  console.log(`Generated ${CHARTS.length * 2} SVGs in ${OUT_DIR} and synced README.md cache-busting refs`);
}
