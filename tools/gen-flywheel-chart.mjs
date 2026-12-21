#!/usr/bin/env node
// Render the DSO neon oscilloscope SVG showing the typurs <-> purust/gopurs ecosystem flywheel.
import { createHash } from "node:crypto";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const ROOT = fileURLToPath(new URL("../", import.meta.url));
const OUT_DIR = join(ROOT, "docs/assets");
mkdirSync(OUT_DIR, { recursive: true });

const MONO = "ui-monospace, SFMono-Regular, 'SF Mono', Menlo, Consolas, monospace";
const SANS = "-apple-system, BlinkMacSystemFont, 'Segoe UI', Helvetica, Arial, sans-serif";
const esc = s => String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");

function render() {
  const W = 860, H = 208;
  const cards = [
    {
      x: 24, y: 42, w: 216, h: 98,
      tag: "01 · STRESS TEST",
      title: "typurs",
      line1: "1,860+ real TS files",
      line2: "structural types & node_modules",
      cStart: "#0E3C56", cEnd: "#38BDF8", sStart: "#229CD8", sEnd: "#7DD3FC", glow: "#38BDF8", hi: "#7DD3FC",
    },
    {
      x: 322, y: 42, w: 216, h: 98,
      tag: "02 · GENERAL PASSES",
      title: "purust & gopurs",
      line1: "fusion, unboxing, loop opts",
      line2: "parallelism & memory layout",
      cStart: "#14523E", cEnd: "#30D99B", sStart: "#28CA90", sEnd: "#63F5BF", glow: "#3AE8A7", hi: "#63F5BF",
    },
    {
      x: 620, y: 42, w: 216, h: 98,
      tag: "03 · ECOSYSTEM GAIN",
      title: "Every PureScript App",
      line1: "typurs, cst, tidy, and yours",
      line2: "fast idiomatic pure FP by default",
      cStart: "#2E4A11", cEnd: "#90DF2E", sStart: "#82CE26", sEnd: "#BFF74A", glow: "#A3E635", hi: "#BFF74A",
    },
  ];

  const aria =
    "Ecosystem flywheel: typurs exposes real-world bottlenecks, driving general optimizations in purust and gopurs that accelerate every PureScript project";

  const extraDefs = cards.map((c, i) => `    <linearGradient id="cfill-${i}" x1="0%" y1="0%" x2="100%" y2="100%">
      <stop offset="0%" stop-color="${c.cStart}" stop-opacity="0.34"/>
      <stop offset="100%" stop-color="${c.cEnd}" stop-opacity="0.16"/>
    </linearGradient>
    <linearGradient id="cstroke-${i}" x1="0%" y1="0%" x2="100%" y2="0%">
      <stop offset="0%" stop-color="${c.sStart}"/>
      <stop offset="100%" stop-color="${c.sEnd}"/>
    </linearGradient>`).join("\n") + `
    <linearGradient id="arrow-12" gradientUnits="userSpaceOnUse" x1="242" y1="91" x2="320" y2="91">
      <stop offset="0%" stop-color="#38BDF8"/>
      <stop offset="100%" stop-color="#30D99B"/>
    </linearGradient>
    <linearGradient id="arrow-23" gradientUnits="userSpaceOnUse" x1="540" y1="91" x2="618" y2="91">
      <stop offset="0%" stop-color="#30D99B"/>
      <stop offset="100%" stop-color="#A3E635"/>
    </linearGradient>
    <linearGradient id="loop-back" gradientUnits="userSpaceOnUse" x1="430" y1="176" x2="132" y2="176">
      <stop offset="0%" stop-color="#30D99B"/>
      <stop offset="100%" stop-color="#38BDF8"/>
    </linearGradient>`;

  const out = [
    `<svg xmlns="http://www.w3.org/2000/svg" width="${W}" height="${H}" viewBox="0 0 ${W} ${H}" role="img" aria-label="${esc(aria)}">`,
    `  <defs>`,
    `    <radialGradient id="dso-bg" cx="50%" cy="45%" r="72%">`,
    `      <stop offset="0%" stop-color="#0E1822"/>`,
    `      <stop offset="100%" stop-color="#080D13"/>`,
    `    </radialGradient>`,
    `    <clipPath id="panel-clip">`,
    `      <rect x="1" y="1" width="${W - 2}" height="${H - 2}" rx="11.5"/>`,
    `    </clipPath>`,
    `    <pattern id="dso-subgrid" x="20" y="20" width="40" height="40" patternUnits="userSpaceOnUse">`,
    `      <path d="M 40 0 L 0 0 0 40" fill="none" stroke="#0F1C28" stroke-width="0.75"/>`,
    `    </pattern>`,
    `    <filter id="glow-soft" filterUnits="userSpaceOnUse" x="0" y="0" width="${W}" height="${H}">`,
    `      <feGaussianBlur stdDeviation="3.0"/>`,
    `    </filter>`,
    `    <filter id="glow-strong" filterUnits="userSpaceOnUse" x="0" y="0" width="${W}" height="${H}">`,
    `      <feGaussianBlur stdDeviation="4.5"/>`,
    `    </filter>`,
    extraDefs,
    `  </defs>`,
    `  <rect x="0.5" y="0.5" width="${W - 1}" height="${H - 1}" rx="12" fill="url(#dso-bg)" stroke="#1E3245" stroke-width="1"/>`,
    `  <rect x="1" y="1" width="${W - 2}" height="${H - 2}" fill="url(#dso-subgrid)" clip-path="url(#panel-clip)"/>`,
    `  <rect x="1.5" y="1.5" width="${W - 3}" height="${H - 3}" rx="11" fill="none" stroke="#2D4A64" stroke-opacity="0.35" stroke-width="0.75"/>`,
    `  <path d="M 9 19 V 9 H 19 M ${W - 19} 9 H ${W - 9} V 19 M 9 ${H - 19} V ${H - 9} H 19 M ${W - 19} ${H - 9} H ${W - 9} V ${H - 19}" fill="none" stroke="#3F6485" stroke-width="1.1" stroke-linecap="square"/>`,
    `  <text x="24" y="25" font-family="${MONO}" font-size="10" font-weight="600" letter-spacing="1.1" fill="#6E8DA8">ECOSYSTEM FLYWHEEL</text>`,
    `  <text x="${W - 24}" y="25" text-anchor="end" font-family="${MONO}" font-size="10" fill="#52718C">REAL-WORLD WORKLOAD · GENERAL BACKEND PASSES</text>`,
    `  <line x1="24" y1="33" x2="${W - 24}" y2="33" stroke="#162736" stroke-width="0.9"/>`,
  ];

  const cy = 91;
  out.push(
    `  <line x1="244" y1="${cy}" x2="312" y2="${cy}" stroke="#38BDF8" stroke-width="4.5" stroke-opacity="0.32" filter="url(#glow-soft)"/>`,
    `  <line x1="244" y1="${cy}" x2="311" y2="${cy}" stroke="url(#arrow-12)" stroke-width="2.2"/>`,
    `  <polygon points="319,${cy} 309,${cy - 5} 309,${cy + 5}" fill="#30D99B"/>`,
    `  <text x="281" y="${cy - 12}" text-anchor="middle" font-family="${MONO}" font-size="9.5" fill="#8CC5E8">exposes</text>`,
    `  <text x="281" y="${cy + 19}" text-anchor="middle" font-family="${MONO}" font-size="9.5" fill="#7CA1BF">bottlenecks</text>`,
    `  <line x1="542" y1="${cy}" x2="610" y2="${cy}" stroke="#30D99B" stroke-width="4.5" stroke-opacity="0.32" filter="url(#glow-soft)"/>`,
    `  <line x1="542" y1="${cy}" x2="609" y2="${cy}" stroke="url(#arrow-23)" stroke-width="2.2"/>`,
    `  <polygon points="617,${cy} 607,${cy - 5} 607,${cy + 5}" fill="#A3E635"/>`,
    `  <text x="579" y="${cy - 12}" text-anchor="middle" font-family="${MONO}" font-size="9.5" fill="#8DE8C0">accelerates</text>`,
    `  <text x="579" y="${cy + 19}" text-anchor="middle" font-family="${MONO}" font-size="9.5" fill="#7CA1BF">all targets</text>`,
  );

  const pathBack = "M 430 140 V 166 Q 430 176 420 176 H 142 Q 132 176 132 166 V 148";
  out.push(
    `  <path d="${pathBack}" fill="none" stroke="#30D99B" stroke-width="4" stroke-opacity="0.25" filter="url(#glow-soft)"/>`,
    `  <path d="${pathBack}" fill="none" stroke="url(#loop-back)" stroke-width="1.8" stroke-dasharray="5 3"/>`,
    `  <polygon points="132,141 127,151 137,151" fill="#38BDF8"/>`,
    `  <rect x="173" y="165" width="216" height="22" rx="11" fill="#0A131C" stroke="#284A64" stroke-width="1"/>`,
    `  <text x="281" y="179.5" text-anchor="middle" font-family="${MONO}" font-size="9.5" fill="#9BD3EA">faster typurs -&gt; deeper workloads</text>`,
    `  <text x="728" y="179.5" text-anchor="middle" font-family="${MONO}" font-size="9.5" fill="#8CC068">zero target hacks in PureScript code</text>`,
  );

  cards.forEach((c, i) => {
    const cx = c.x + c.w / 2;
    out.push(
      `  <rect x="${c.x}" y="${c.y}" width="${c.w}" height="${c.h}" rx="8" fill="${c.glow}" fill-opacity="0.14" filter="url(#glow-strong)"/>`,
      `  <rect x="${c.x}" y="${c.y}" width="${c.w}" height="${c.h}" rx="8" fill="url(#cfill-${i})" stroke="url(#cstroke-${i})" stroke-width="1.35"/>`,
      `  <line x1="${c.x + 12}" y1="${c.y + 1.5}" x2="${c.x + c.w - 12}" y2="${c.y + 1.5}" stroke="${c.hi}" stroke-opacity="0.72" stroke-width="1.3"/>`,
      `  <text x="${cx}" y="${c.y + 21}" text-anchor="middle" font-family="${MONO}" font-size="9.5" font-weight="600" letter-spacing="0.8" fill="${c.hi}">${esc(c.tag)}</text>`,
      `  <text x="${cx}" y="${c.y + 47}" text-anchor="middle" font-family="${SANS}" font-size="16.5" font-weight="700" fill="#F0F7FC">${esc(c.title)}</text>`,
      `  <text x="${cx}" y="${c.y + 69}" text-anchor="middle" font-family="${SANS}" font-size="11.5" fill="#B7CEE0">${esc(c.line1)}</text>`,
      `  <text x="${cx}" y="${c.y + 85}" text-anchor="middle" font-family="${SANS}" font-size="11" fill="#7D9BB5">${esc(c.line2)}</text>`,
    );
  });

  out.push(`</svg>`, ``);
  return out.join("\n");
}

const svg = render();
const outPath = join(OUT_DIR, "ecosystem-flywheel.svg");
writeFileSync(outPath, svg, "utf8");
const hash = createHash("sha256").update(svg).digest("hex").slice(0, 8);
console.log(`ecosystem-flywheel.svg?v=${hash} (${svg.length} bytes)`);
