#!/usr/bin/env node
// Render a DSO neon oscilloscope SVG chart comparing core compiler LOC across native TypeScript rewrites.
import { createHash } from "node:crypto";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const OUT_DIR = join(ROOT, "docs/assets");
mkdirSync(OUT_DIR, { recursive: true });

const ROWS = [
  { label: "typurs (PureScript)", coreLoc: 62296, bold: true },
  { label: "TypeScript 7 (Go)", coreLoc: 244211, bold: false },
  { label: "tsrs (Rust)", coreLoc: 459748, bold: false },
  { label: "ts-rust (Rust)", coreLoc: 545538, bold: false },
];

const TIERS = {
  green: {
    fillStart: "#14523E",
    fillEnd: "#30D99B",
    strokeStart: "#28CA90",
    strokeEnd: "#63F5BF",
    glow: "#3AE8A7",
    hi: "#63F5BF",
  },
  lime: {
    fillStart: "#2E4A11",
    fillEnd: "#90DF2E",
    strokeStart: "#82CE26",
    strokeEnd: "#BFF74A",
    glow: "#A3E635",
    hi: "#BFF74A",
  },
  yellow: {
    fillStart: "#4F390B",
    fillEnd: "#EAB308",
    strokeStart: "#DFAD12",
    strokeEnd: "#FDE047",
    glow: "#FACC15",
    hi: "#FDE047",
  },
  orange: {
    fillStart: "#54260D",
    fillEnd: "#F2802E",
    strokeStart: "#E87622",
    strokeEnd: "#FCAF5B",
    glow: "#FB923C",
    hi: "#FCAF5B",
  },
  red: {
    fillStart: "#56181E",
    fillEnd: "#F04B4B",
    strokeStart: "#E44B4B",
    strokeEnd: "#FF8080",
    glow: "#F87171",
    hi: "#FF8080",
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

function render() {
  const values = ROWS.map(r => r.coreLoc);
  const minVal = Math.min(...values);
  const maxVal = Math.max(...values);

  const width = 860;
  const rowStep = 40;
  const topY = 32;
  const axisY = topY + ROWS.length * rowStep - 2; // 190
  const height = axisY + 36; // 226

  const plotX = 200;
  const plotW = 632;
  const plotRight = plotX + plotW; // 832
  const axisMax = 700000;
  const majorStep = 100000;
  const minorDivs = 4;

  const aria =
    "Core compiler non-test LOC comparison across native TypeScript rewrites (lower is more compact, linear scale)";

  const usedTiers = [...new Set(ROWS.map(r => barTier(r.coreLoc, minVal, maxVal)))];
  const out = [];

  out.push(
    `<svg xmlns="http://www.w3.org/2000/svg" width="${width}" height="${height}" viewBox="0 0 ${width} ${height}" role="img" aria-label="${esc(aria)}">`,
  );
  out.push(`  <defs>`);
  out.push(`    <radialGradient id="dso-bg" cx="55%" cy="45%" r="72%">`);
  out.push(`      <stop offset="0%" stop-color="#0E1822"/>`);
  out.push(`      <stop offset="100%" stop-color="#080D13"/>`);
  out.push(`    </radialGradient>`);
  out.push(`    <clipPath id="panel-clip">`);
  out.push(`      <rect x="1" y="1" width="${width - 2}" height="${height - 2}" rx="11.5"/>`);
  out.push(`    </clipPath>`);
  out.push(`    <pattern id="dso-subgrid" x="200" y="24" width="40" height="40" patternUnits="userSpaceOnUse">`);
  out.push(`      <path d="M 40 0 L 0 0 0 40" fill="none" stroke="#0F1C28" stroke-width="0.75"/>`);
  out.push(`    </pattern>`);
  out.push(`    <filter id="neon-glow" filterUnits="userSpaceOnUse" x="0" y="0" width="${width}" height="${height}">`);
  out.push(`      <feGaussianBlur stdDeviation="3.4"/>`);
  out.push(`    </filter>`);
  out.push(`    <filter id="neon-glow-strong" filterUnits="userSpaceOnUse" x="0" y="0" width="${width}" height="${height}">`);
  out.push(`      <feGaussianBlur stdDeviation="4.6"/>`);
  out.push(`    </filter>`);

  for (const name of usedTiers) {
    const t = TIERS[name];
    out.push(`    <linearGradient id="fill-${name}" x1="0%" y1="0%" x2="100%" y2="0%">`);
    out.push(`      <stop offset="0%" stop-color="${t.fillStart}" stop-opacity="0.28"/>`);
    out.push(`      <stop offset="100%" stop-color="${t.fillEnd}" stop-opacity="0.46"/>`);
    out.push(`    </linearGradient>`);
    out.push(`    <linearGradient id="fill-${name}-bold" x1="0%" y1="0%" x2="100%" y2="0%">`);
    out.push(`      <stop offset="0%" stop-color="${t.fillStart}" stop-opacity="0.35"/>`);
    out.push(`      <stop offset="100%" stop-color="${t.fillEnd}" stop-opacity="0.56"/>`);
    out.push(`    </linearGradient>`);
    out.push(`    <linearGradient id="stroke-${name}" x1="0%" y1="0%" x2="100%" y2="0%">`);
    out.push(`      <stop offset="0%" stop-color="${t.strokeStart}"/>`);
    out.push(`      <stop offset="100%" stop-color="${t.strokeEnd}"/>`);
    out.push(`    </linearGradient>`);
  }
  out.push(`  </defs>`);

  // Panel background + oscilloscope subgrid
  out.push(`  <rect x="0.5" y="0.5" width="${width - 1}" height="${height - 1}" rx="12" fill="url(#dso-bg)" stroke="#1E3245" stroke-width="1"/>`);
  out.push(`  <rect x="1" y="1" width="${width - 2}" height="${height - 2}" fill="url(#dso-subgrid)" clip-path="url(#panel-clip)"/>`);

  // Horizontal row dividers
  const sepYs = [];
  for (let i = 0; i < ROWS.length - 1; i++) {
    const sy = topY + (i + 1) * rowStep - 8; // 64, 104, 144
    sepYs.push(sy);
    out.push(`  <line x1="20" y1="${sy.toFixed(1)}" x2="${plotRight}" y2="${sy.toFixed(1)}" stroke="#132231" stroke-width="0.9"/>`);
  }

  // Vertical Y-axis and major gridlines + crosshairs
  out.push(`  <line x1="${plotX.toFixed(1)}" y1="20" x2="${plotX.toFixed(1)}" y2="${axisY}" stroke="#2C4862" stroke-width="1.2"/>`);
  for (let v = majorStep; v <= axisMax; v += majorStep) {
    const x = plotX + (v / axisMax) * plotW;
    out.push(`  <line x1="${x.toFixed(1)}" y1="20" x2="${x.toFixed(1)}" y2="${axisY}" stroke="#1B2F42" stroke-width="0.95"/>`);
    for (const sy of sepYs) {
      out.push(
        `  <path d="M ${(x - 2.5).toFixed(1)} ${sy.toFixed(1)} H ${(x + 2.5).toFixed(1)} M ${x.toFixed(1)} ${(sy - 2.5).toFixed(1)} V ${(sy + 2.5).toFixed(1)}" stroke="#2D4A64" stroke-width="0.9"/>`,
      );
    }
  }

  // Subtle inner frame + oscilloscope corner L-brackets
  out.push(`  <rect x="1.5" y="1.5" width="${width - 3}" height="${height - 3}" rx="11" fill="none" stroke="#2D4A64" stroke-opacity="0.35" stroke-width="0.75"/>`);
  out.push(
    `  <path d="M 9 19 V 9 H 19 M ${width - 19} 9 H ${width - 9} V 19 M 9 ${height - 19} V ${height - 9} H 19 M ${width - 19} ${height - 9} H ${width - 9} V ${height - 19}" fill="none" stroke="#3F6485" stroke-width="1.1" stroke-linecap="square"/>`,
  );

  // Bottom X-axis, major/minor ticks, and labels
  out.push(`  <line x1="${plotX}" y1="${axisY}" x2="${plotRight}" y2="${axisY}" stroke="#2C4862" stroke-width="1"/>`);
  for (let v = 0; v <= axisMax; v += majorStep) {
    const x = plotX + (v / axisMax) * plotW;
    out.push(`  <line x1="${x.toFixed(1)}" y1="${(axisY - 4.5).toFixed(1)}" x2="${x.toFixed(1)}" y2="${(axisY + 4.5).toFixed(1)}" stroke="#4D7396" stroke-width="1.15"/>`);
    const label = v === 0 ? "0" : v === axisMax ? `${v / 1000}k LOC` : `${v / 1000}k`;
    const anchor = v === axisMax ? "end" : "middle";
    out.push(
      `  <text x="${x.toFixed(1)}" y="${axisY + 19}" text-anchor="${anchor}" font-family="ui-monospace, SFMono-Regular, 'SF Mono', Menlo, Consolas, monospace" font-size="11" fill="#7B9AB6">${label}</text>`,
    );
    if (v < axisMax) {
      for (let m = 1; m < minorDivs; m++) {
        const mx = plotX + ((v + (majorStep * m) / minorDivs) / axisMax) * plotW;
        const isHalf = m === minorDivs / 2;
        out.push(
          `  <line x1="${mx.toFixed(1)}" y1="${(axisY - (isHalf ? 4.5 : 2.8)).toFixed(1)}" x2="${mx.toFixed(1)}" y2="${(axisY + (isHalf ? 2.5 : 1.5)).toFixed(1)}" stroke="#284158" stroke-width="${isHalf ? "1" : "0.8"}"/>`,
        );
      }
    }
  }

  // Row tick notches on Y-axis
  ROWS.forEach((_r, i) => {
    const cy = topY + i * rowStep + 12;
    out.push(`  <line x1="195" y1="${cy.toFixed(1)}" x2="200" y2="${cy.toFixed(1)}" stroke="#4D7396" stroke-width="1"/>`);
  });

  // Left-bottom caption
  out.push(
    `  <text x="175" y="${axisY + 19}" text-anchor="end" font-family="ui-monospace, SFMono-Regular, 'SF Mono', Menlo, Consolas, monospace" font-size="10" fill="#6E8DA8">core LOC · linear scale</text>`,
  );

  // Neon bars
  ROWS.forEach((row, i) => {
    const by = topY + i * rowStep;
    const tier = barTier(row.coreLoc, minVal, maxVal);
    const t = TIERS[tier];
    const barW = Math.max(8, (row.coreLoc / axisMax) * plotW);
    const fillId = row.bold ? `fill-${tier}-bold` : `fill-${tier}`;
    const glowFilter = row.bold ? "neon-glow-strong" : "neon-glow";
    const glowW = row.bold ? "3.4" : "2.5";
    const glowOp = row.bold ? "0.80" : "0.58";
    const strokeW = row.bold ? "1.75" : "1.5";
    const bx = plotX + 0.8;
    const bw = barW - 0.8;

    out.push(`  <rect x="${plotX}" y="${by.toFixed(1)}" width="${plotW}" height="24" rx="5" fill="#0A121B" fill-opacity="0.65" stroke="#172838" stroke-width="0.75"/>`);
    out.push(`  <rect x="${bx.toFixed(1)}" y="${(by + 0.8).toFixed(1)}" width="${bw.toFixed(1)}" height="22.4" rx="4.5" fill="none" stroke="${t.glow}" stroke-width="${glowW}" stroke-opacity="${glowOp}" filter="url(#${glowFilter})"/>`);
    out.push(`  <rect x="${bx.toFixed(1)}" y="${(by + 0.8).toFixed(1)}" width="${bw.toFixed(1)}" height="22.4" rx="4.5" fill="url(#${fillId})"/>`);
    out.push(`  <line x1="${(bx + 4.2).toFixed(1)}" y1="${(by + 2.3).toFixed(1)}" x2="${(bx + bw - 4.2).toFixed(1)}" y2="${(by + 2.3).toFixed(1)}" stroke="${t.hi}" stroke-opacity="0.20" stroke-width="0.9" stroke-linecap="round"/>`);
    out.push(`  <rect x="${bx.toFixed(1)}" y="${(by + 0.8).toFixed(1)}" width="${bw.toFixed(1)}" height="22.4" rx="4.5" fill="none" stroke="url(#stroke-${tier})" stroke-width="${strokeW}"/>`);
  });

  // Row labels + values
  ROWS.forEach((row, i) => {
    const ty = topY + i * rowStep + 16.3;
    const barW = Math.max(8, (row.coreLoc / axisMax) * plotW);
    const vx = plotX + barW + 11.8;
    const ratio = (row.coreLoc / minVal).toFixed(1);
    const labelColor = row.bold ? "#F3F9FF" : "#C4D5E5";
    const labelWeight = row.bold ? "650" : "400";
    const valColor = row.bold ? "#73F7C4" : "#BACDE0";
    const valWeight = row.bold ? "650" : "500";
    out.push(
      `  <text x="186" y="${ty.toFixed(1)}" text-anchor="end" font-family="-apple-system, BlinkMacSystemFont, 'Segoe UI', Helvetica, Arial, sans-serif" font-size="13" font-weight="${labelWeight}" fill="${labelColor}">${esc(row.label)}</text>`,
    );
    out.push(
      `  <text x="${vx.toFixed(1)}" y="${ty.toFixed(1)}" text-anchor="start" font-family="ui-monospace, SFMono-Regular, 'SF Mono', Menlo, Consolas, monospace" font-size="12.5" font-weight="${valWeight}" fill="${valColor}">${fmtInt(row.coreLoc)} (${ratio}×)</text>`,
    );
  });

  out.push(`</svg>`, "");
  return out.join("\n");
}

const svg = render();
const outPath = join(OUT_DIR, "loc-comparison.svg");
writeFileSync(outPath, svg);
const sha8 = createHash("sha256").update(svg).digest("hex").slice(0, 8);
console.log(`loc-comparison.svg?v=${sha8}`);
