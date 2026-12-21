#!/usr/bin/env node
// Render light and dark SVG charts comparing core compiler LOC across native TypeScript rewrites.
import { createHash } from "node:crypto";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const OUT_DIR = join(ROOT, "docs/assets");
mkdirSync(OUT_DIR, { recursive: true });

const ROWS = [
  {
    label: "typurs",
    sub: "PureScript (+ 6.1k Rust runtime FFI)",
    coreLoc: 62296,
    pursLoc: 56220,
    totalLoc: 62296,
  },
  {
    label: "TypeScript 7 (tsgo)",
    sub: "Go",
    coreLoc: 244211,
    totalLoc: 316251,
  },
  {
    label: "tsrs (Cloudflare / Oxc)",
    sub: "Rust",
    coreLoc: 459748,
    totalLoc: 567417,
  },
  {
    label: "ts-rust (tsc-rs)",
    sub: "Rust",
    coreLoc: 545538,
    totalLoc: 740557,
  },
];

const themes = {
  light: {
    bg: "#ffffff",
    ink: "#142434",
    dim: "#506376",
    line: "#dce4ec",
    grid: "#eaf0f5",
    track: "#f2f6fa",
    tiers: {
      green: "#00705b",
      lime: "#4d8b1f",
      yellow: "#b58500",
      orange: "#c85a17",
      red: "#c42b2b",
    },
  },
  dark: {
    bg: "#0d1117",
    ink: "#f0f6fc",
    dim: "#a3b4c6",
    line: "#2b3847",
    grid: "#1a2430",
    track: "#161f2b",
    tiers: {
      green: "#51dbb3",
      lime: "#9be053",
      yellow: "#f2c94c",
      orange: "#ffa057",
      red: "#ff6b6b",
    },
  },
};

const esc = s => String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");
const fmtInt = n => n.toLocaleString("en-US");

// Automatic 5-tier color selection weighted by relative delta (max - min) / max.
// Linear scale: t = (v - min) / max when max > min and max > 0, else 0.
function barTier(value, minVal, maxVal) {
  const t = maxVal > minVal && maxVal > 0 ? (value - minVal) / maxVal : 0;
  if (t < 0.2) return "green";
  if (t < 0.4) return "lime";
  if (t < 0.6) return "yellow";
  if (t < 0.8) return "orange";
  return "red";
}

function render(mode) {
  const c = themes[mode];
  const values = ROWS.map(r => r.coreLoc);
  const minVal = Math.min(...values);
  const maxVal = Math.max(...values);
  const axisMax = 550000;

  const width = 920;
  const headerBottom = 104;
  const rowStep = 62;
  const height = headerBottom + ROWS.length * rowStep + 56;

  const barX = 276;
  const barMaxW = 454;
  const locX = 816;
  const ratioX = 891;

  const title = "Core compiler size (LOC)";
  const desc = ROWS.map(r => `${r.label}: ${fmtInt(r.coreLoc)} LOC (${(r.coreLoc / minVal).toFixed(1)}x)`).join(". ");

  const out = [
    `<svg xmlns="http://www.w3.org/2000/svg" width="${width}" height="${height}" viewBox="0 0 ${width} ${height}" role="img" aria-labelledby="title description">`,
    `<title id="title">${esc(title)}</title><desc id="description">${esc(desc)}</desc>`,
    `<rect x="1" y="1" width="${width - 2}" height="${height - 2}" rx="16" stroke="${c.line}" fill="${c.bg}"/>`,
  ];

  const text = (x, y, label, size = 14, color = c.dim, weight = 500, anchor = "start", mono = false) => {
    const font = mono
      ? "ui-monospace, SFMono-Regular, Menlo, monospace"
      : "-apple-system, BlinkMacSystemFont, Segoe UI, sans-serif";
    out.push(
      `<text x="${x}" y="${y}" text-anchor="${anchor}" font-family="${font}" font-size="${size}" font-weight="${weight}" fill="${color}">${esc(label)}</text>`,
    );
  };

  const rect = (x, y, w, h, fill, radius = 0, opacity = null) => {
    const op = opacity !== null ? ` fill-opacity="${opacity}"` : "";
    out.push(`<rect x="${x}" y="${y}" width="${w}" height="${h}" rx="${radius}" fill="${fill}"${op}/>`);
  };

  text(27, 38, title, 24, c.ink, 700);
  text(891, 36, "Lower is more compact", 15, c.dim, 600, "end");
  text(27, 64, "Non-test core compiler source lines  ·  Excluding LSP, linter and Effect plugin", 15);

  // Column headers
  text(27, 94, "Project", 13, c.dim, 600);
  text(locX, 94, "Core LOC", 13, c.dim, 600, "end");
  text(ratioX, 94, "Ratio", 13, c.dim, 600, "end");

  // Draw bar tracks first so subtle grid lines stay visible inside tracks
  ROWS.forEach((_row, idx) => {
    const y = headerBottom + idx * rowStep;
    rect(barX, y + 16, barMaxW, 24, c.track, 5);
  });

  // Grid ticks along bar region
  const gridTop = 104;
  const gridHeight = ROWS.length * rowStep - 10;
  for (const tick of [0, 100000, 200000, 300000, 400000, 500000]) {
    const tx = barX + (tick / axisMax) * barMaxW;
    rect(tx.toFixed(1), gridTop, 1, gridHeight, tick === 0 ? c.line : c.grid);
    if (tick > 0) {
      text(tx.toFixed(1), 94, `${tick / 1000}k`, 12, c.dim, 500, "middle", true);
    }
  }

  ROWS.forEach((row, idx) => {
    const y = headerBottom + idx * rowStep;
    const tier = barTier(row.coreLoc, minVal, maxVal);
    const color = c.tiers[tier];
    const barW = Math.max(4, (row.coreLoc / axisMax) * barMaxW);
    const ratio = row.coreLoc / minVal;

    text(27, y + 23, row.label, 16, c.ink, 650);
    text(27, y + 42, row.sub, 13, c.dim, 500);

    // Value bar
    rect(barX, y + 16, barW.toFixed(1), 24, color, 5);

    text(locX, y + 33, fmtInt(row.coreLoc), 14, c.ink, 600, "end", true);
    text(ratioX, y + 33, `${ratio.toFixed(1)}×`, 15, color, 700, "end", true);

    if (idx < ROWS.length - 1) {
      rect(27, y + rowStep - 2, width - 54, 1, c.line);
    }
  });

  rect(27, height - 44, width - 54, 1, c.line);
  text(
    27,
    height - 17,
    "typurs core: 56,220 PureScript + 6,076 Rust runtime FFI (310 JS FFI on Node)  ·  Linear scale  ·  WIP strict ESNext",
    13.5,
  );

  out.push("</svg>", "");
  return out.join("\n");
}

for (const mode of ["dark", "light"]) {
  const svg = render(mode);
  const outPath = join(OUT_DIR, `loc-comparison-${mode}.svg`);
  writeFileSync(outPath, svg);
  const sha8 = createHash("sha256").update(svg).digest("hex").slice(0, 8);
  console.log(`loc-comparison-${mode}.svg?v=${sha8}`);
}
