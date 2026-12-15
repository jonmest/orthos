open Ears.Ast

(* The document up to the page title *)
let page_open =
  {|<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8" />
<meta name="viewport" content="width=device-width, initial-scale=1.0" />
<title>|}

(* The rest of the title and the stylesheet *)
let page_style =
  {| — Orthos Interactive Spec Diagram</title>
<style>
  :root {
    --bg: #0f172a; --grid: #1e293b; --panel: #1e293b; --border: #334155;
    --text: #f1f5f9; --muted: #94a3b8; --accent: #38bdf8;
    --accent2: #a78bfa; --danger: #fb7185; --ok: #34d399;
    --node-bg: #1e293b; --node-stroke: #64748b; --pill-bg: #0f172a;
    --pill-stroke: #334155; --pill-text: #e2e8f0;
  }
  body.light {
    --bg: #f8fafc; --grid: #e2e8f0; --panel: #ffffff; --border: #cbd5e1;
    --text: #0f172a; --muted: #64748b; --accent: #0284c7;
    --accent2: #7c3aed; --danger: #e11d48; --ok: #059669;
    --node-bg: #ffffff; --node-stroke: #94a3b8; --pill-bg: #ffffff;
    --pill-stroke: #cbd5e1; --pill-text: #1e293b;
  }
  * { box-sizing: border-box; margin: 0; padding: 0; }
  body { font-family: ui-sans-serif, system-ui, -apple-system, sans-serif; background: var(--bg); color: var(--text); height: 100vh; display: flex; flex-direction: column; overflow: hidden; }
  header { display: flex; align-items: center; justify-content: space-between; padding: 10px 16px; background: var(--panel); border-bottom: 1px solid var(--border); gap: 10px; flex-wrap: wrap; }
  .title { display: flex; align-items: center; gap: 10px; }
  .title h1 { font-size: 16px; font-weight: 700; }
  .badge { font-size: 11px; padding: 2px 8px; border-radius: 999px; background: #0ea5e922; color: var(--accent); border: 1px solid #38bdf844; }
  .toolbar { display: flex; align-items: center; gap: 6px; flex-wrap: wrap; }
  .toolbar input { background: var(--bg); color: var(--text); border: 1px solid var(--border); border-radius: 6px; padding: 5px 10px; font-size: 12px; width: 190px; }
  .toolbar button { background: var(--bg); color: var(--text); border: 1px solid var(--border); border-radius: 6px; padding: 5px 10px; font-size: 12px; cursor: pointer; }
  .toolbar button:hover { border-color: var(--accent); color: var(--accent); }
  .toolbar button.primary { background: #0284c7; color: #fff; border-color: #0ea5e9; }
  .toolbar button.primary:hover { background: #0369a1; color: #fff; }
  main { flex: 1; display: flex; min-height: 0; }
  #canvas-wrap { flex: 1; position: relative; overflow: hidden; cursor: grab; background: radial-gradient(circle at 1px 1px, var(--grid) 1px, transparent 0) 0 0 / 24px 24px; }
  #canvas-wrap:active { cursor: grabbing; }
  svg { width: 100%; height: 100%; display: block; user-select: none; }
  aside { width: 350px; background: var(--panel); border-left: 1px solid var(--border); padding: 16px; overflow-y: auto; font-size: 13px; }
  aside h2 { font-size: 15px; margin-bottom: 8px; color: var(--accent); }
  aside h3 { font-size: 11px; text-transform: uppercase; letter-spacing: 0.06em; color: var(--muted); margin: 14px 0 6px; }
  .card { background: var(--bg); border: 1px solid var(--border); border-radius: 8px; padding: 8px 10px; margin-bottom: 8px; }
  .rule-id { font-family: ui-monospace, monospace; font-size: 11px; color: var(--accent2); font-weight: 600; }
  .code { font-family: ui-monospace, monospace; font-size: 12px; color: var(--text); word-break: break-word; margin-top: 3px; }
  .forbid { border-color: #fb718566; }
  .forbid .rule-id { color: var(--danger); }
  .decline { border-style: dashed; }
  .decline .rule-id { color: var(--muted); }
  .dimmed { opacity: 0.14; }
  .node { cursor: grab; }
  .node:active { cursor: grabbing; }
  .edge, .pill { cursor: pointer; }
  .hint { font-size: 12px; color: var(--muted); line-height: 1.5; }
</style>
|}

(* The toolbar, canvas and inspector markup, up to the script *)
let page_markup =
  {|</head>
<body>
<header>
  <div class="title">
    <h1 id="domain-title"></h1>
    <span class="badge" id="stats-badge"></span>
  </div>
  <div class="toolbar">
    <input id="search" type="text" placeholder="Filter state, event, rule..." />
    <button id="layout-toggle" title="Switch layout">Layout: Layered</button>
    <button id="theme-toggle" title="Switch Light/Dark theme">Theme: Dark</button>
    <button id="zoom-in" title="Zoom In">+</button>
    <button id="zoom-out" title="Zoom Out">-</button>
    <button id="fit">Fit</button>
    <button id="reset">Reset Focus</button>
    <button id="export-svg" class="primary">Export SVG</button>
    <button id="export-png" class="primary">Export PNG</button>
  </div>
</header>
<main>
  <div id="canvas-wrap"><svg id="svg" xmlns="http://www.w3.org/2000/svg"></svg></div>
  <aside id="inspector"></aside>
</main>
<script>
|}

(* The script: DOM handles, SVG helpers and theme access *)
let script_prelude =
  {|document.getElementById("domain-title").textContent = SPEC.domain;
document.getElementById("stats-badge").textContent =
  `${SPEC.states.length} states · ${SPEC.transitions.length} transitions · ${SPEC.declines.length} rejects/ignores · ${SPEC.invariants.length + SPEC.forbids.length} invariants`;

const svg = document.getElementById("svg");
const wrap = document.getElementById("canvas-wrap");
const inspector = document.getElementById("inspector");
const NS = "http://www.w3.org/2000/svg";
const NODE_W = 160, NODE_H = 52;

function el(tag, attrs = {}, text = null) {
  const node = document.createElementNS(NS, tag);
  for (const [k, v] of Object.entries(attrs)) node.setAttribute(k, String(v));
  if (text !== null) node.textContent = text;
  return node;
}

function escapeHtml(text) {
  return text.replace(/[&<>"']/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" })[c]);
}

function cssVar(name) {
  return getComputedStyle(document.body).getPropertyValue(name).trim();
}

|}

(* The script: layered and circular node layouts *)
let script_layout =
  {|// Compute BFS layered layout (left-to-right) or circular layout
let layoutMode = "layered";
const pos = {};

function computeLayeredLayout() {
  const depth = {};
  const q = [];
  depth[SPEC.initial.state] = 0;
  q.push(SPEC.initial.state);
  while (q.length > 0) {
    const cur = q.shift();
    SPEC.transitions.forEach((t) => {
      if (t.from === cur && t.to !== cur && depth[t.to] === undefined) {
        depth[t.to] = depth[cur] + 1;
        q.push(t.to);
      }
    });
  }
  let maxD = 0;
  SPEC.states.forEach((s) => {
    if (depth[s] === undefined) depth[s] = maxD + 1;
    if (depth[s] > maxD) maxD = depth[s];
  });
  const layers = {};
  SPEC.states.forEach((s) => {
    const d = depth[s];
    if (!layers[d]) layers[d] = [];
    layers[d].push(s);
  });
  const COL_GAP = 380;
  const ROW_GAP = 220;
  Object.entries(layers).forEach(([dStr, nodes]) => {
    const d = Number(dStr);
    const totalH = (nodes.length - 1) * ROW_GAP;
    nodes.forEach((s, idx) => {
      pos[s] = { x: 140 + d * COL_GAP, y: 260 - totalH / 2 + idx * ROW_GAP };
    });
  });
}

function computeCircularLayout() {
  const N = SPEC.states.length;
  const R = Math.max(260, N * 68);
  const CX = R + 180, CY = R + 160;
  SPEC.states.forEach((s, i) => {
    const angle = -Math.PI / 2 + (2 * Math.PI * i) / Math.max(N, 1);
    pos[s] = { x: CX + R * Math.cos(angle), y: CY + R * Math.sin(angle) };
  });
}

computeLayeredLayout();

|}

(* The script: the SVG skeleton *)
let script_svg_setup =
  {|// SVG structure
const defs = el("defs");
const marker = el("marker", { id: "arrow", viewBox: "0 0 10 10", refX: "9", refY: "5", markerWidth: "8", markerHeight: "8", orient: "auto-start-reverse" });
const markerPath = el("path", { d: "M 0 1 L 10 5 L 0 9 z", fill: "#38bdf8" });
marker.appendChild(markerPath);
defs.appendChild(marker);
svg.appendChild(defs);

const viewport = el("g", { id: "viewport" });
const edgesLayer = el("g", { id: "edges" });
const nodesLayer = el("g", { id: "nodes" });
viewport.appendChild(edgesLayer);
viewport.appendChild(nodesLayer);
svg.appendChild(viewport);

|}

(* The script: drawing nodes, edges and edge labels *)
let script_graph =
  {|// Helper: ray intersection with node rectangle border
function rectAnchor(cx, cy, tx, ty, pad = 6) {
  const dx = tx - cx, dy = ty - cy;
  if (dx === 0 && dy === 0) return { x: cx, y: cy };
  const hw = NODE_W / 2 + pad, hh = NODE_H / 2 + pad;
  const sx = Math.abs(dx) > 0 ? hw / Math.abs(dx) : Infinity;
  const sy = Math.abs(dy) > 0 ? hh / Math.abs(dy) : Infinity;
  const t = Math.min(sx, sy);
  return { x: cx + dx * t, y: cy + dy * t };
}

let activeFocus = null; // { type: 'state', name } | { type: 'edge', idx } | null
let nodeEls = {};
let edgeItems = []; // { g, t, idx }

function renderGraph() {
  edgesLayer.innerHTML = "";
  nodesLayer.innerHTML = "";
  nodeEls = {};
  edgeItems = [];

  const accent = cssVar("--accent") || "#38bdf8";
  const okColor = cssVar("--ok") || "#34d399";
  const nodeBg = cssVar("--node-bg") || "#1e293b";
  const nodeStroke = cssVar("--node-stroke") || "#64748b";
  const textColor = cssVar("--text") || "#f1f5f9";
  const pillBg = cssVar("--pill-bg") || "#0f172a";
  const pillStroke = cssVar("--pill-stroke") || "#334155";
  const pillText = cssVar("--pill-text") || "#e2e8f0";
  markerPath.setAttribute("fill", accent);

  // Separate self-transitions from inter-state transitions
  const selfByState = {};
  const inter = [];
  SPEC.transitions.forEach((t, idx) => {
    if (t.from === t.to) {
      if (!selfByState[t.from]) selfByState[t.from] = [];
      selfByState[t.from].push({ t, idx });
    } else {
      inter.push({ t, idx });
    }
  });

  // 1. Render inter-state edges grouped by directed pair
  const pairGroups = {};
  inter.forEach((item) => {
    const k = `${item.t.from}->${item.t.to}`;
    if (!pairGroups[k]) pairGroups[k] = [];
    pairGroups[k].push(item);
  });

  Object.entries(pairGroups).forEach(([k, group]) => {
    const first = group[0].t;
    const hasReverse = Boolean(pairGroups[`${first.to}->${first.from}`]);
    const p1 = pos[first.from], p2 = pos[first.to];
    if (!p1 || !p2) return;

    const dx = p2.x - p1.x, dy = p2.y - p1.y;
    const dist = Math.hypot(dx, dy) || 1;
    const nx = -dy / dist, ny = dx / dist;

    group.forEach(({ t, idx }, i) => {
      const g = el("g", { class: "edge", "data-idx": idx });
      const baseCurve = hasReverse ? 62 : 0;
      const spread = (i - (group.length - 1) / 2) * 44;
      const offset = baseCurve + spread;
      const mx = (p1.x + p2.x) / 2 + nx * offset;
      const my = (p1.y + p2.y) / 2 + ny * offset;
      const start = rectAnchor(p1.x, p1.y, mx, my, 4);
      const end = rectAnchor(p2.x, p2.y, mx, my, 6);
      const d = `M ${start.x} ${start.y} Q ${mx} ${my} ${end.x} ${end.y}`;
      const lx = (start.x + 2 * mx + end.x) / 4;
      const ly = (start.y + 2 * my + end.y) / 4;

      g.appendChild(el("path", { d, fill: "none", stroke: accent, "stroke-width": "2", "marker-end": "url(#arrow)" }));
      const label = `${t.event} [${t.id}]`;
      const lw = label.length * 6.8 + 16;
      g.appendChild(el("rect", { x: lx - lw / 2, y: ly - 11, width: lw, height: 22, rx: 6, fill: pillBg, stroke: pillStroke, "stroke-width": "1.2" }));
      g.appendChild(el("text", { x: lx, y: ly + 4, "text-anchor": "middle", fill: pillText, "font-size": "11.5", "font-family": "ui-monospace, monospace" }, label));
      g.addEventListener("click", (e) => { e.stopPropagation(); focusTransition(idx); });
      edgesLayer.appendChild(g);
      edgeItems.push({ g, t, idx });
    });
  });

  // 2. Render self-transitions as ONE clean loop arc + stacked clickable pills!
  Object.entries(selfByState).forEach(([s, items]) => {
    const p = pos[s];
    if (!p) return;
    const loopG = el("g", { class: "self-loop-arc" });
    const sx = p.x - 28, sy = p.y + NODE_H / 2 + 2;
    const ex = p.x + 28, ey = p.y + NODE_H / 2 + 4;
    const d = `M ${sx} ${sy} C ${sx - 26} ${sy + 52}, ${ex + 26} ${ey + 52}, ${ex} ${ey}`;
    loopG.appendChild(el("path", { d, fill: "none", stroke: accent, "stroke-width": "1.8", "stroke-dasharray": "4 3", "marker-end": "url(#arrow)" }));
    edgesLayer.appendChild(loopG);

    items.forEach(({ t, idx }, i) => {
      const g = el("g", { class: "edge pill", "data-idx": idx });
      const label = `${t.event} [${t.id}]`;
      const lw = label.length * 6.8 + 16;
      const lx = p.x;
      const ly = p.y + NODE_H / 2 + 52 + i * 26;
      g.appendChild(el("rect", { x: lx - lw / 2, y: ly - 11, width: lw, height: 22, rx: 6, fill: pillBg, stroke: pillStroke, "stroke-width": "1.2" }));
      g.appendChild(el("text", { x: lx, y: ly + 4, "text-anchor": "middle", fill: pillText, "font-size": "11.5", "font-family": "ui-monospace, monospace" }, label));
      g.addEventListener("click", (e) => { e.stopPropagation(); focusTransition(idx); });
      edgesLayer.appendChild(g);
      edgeItems.push({ g, t, idx });
    });
  });

  // 3. Render draggable state nodes
  SPEC.states.forEach((s) => {
    const { x, y } = pos[s];
    const g = el("g", { class: "node", "data-state": s });
    const isInitial = s === SPEC.initial.state;
    g.appendChild(el("rect", {
      x: x - NODE_W / 2, y: y - NODE_H / 2, width: NODE_W, height: NODE_H, rx: 12,
      fill: nodeBg, stroke: isInitial ? okColor : nodeStroke, "stroke-width": isInitial ? "2.5" : "1.8"
    }));
    g.appendChild(el("text", { x, y: y + 5, "text-anchor": "middle", fill: textColor, "font-size": "13.5", "font-weight": "600" }, s));
    if (isInitial) {
      g.appendChild(el("text", { x, y: y - NODE_H / 2 - 8, "text-anchor": "middle", fill: okColor, "font-size": "10", "font-weight": "700" }, "INITIAL"));
    }

    // Drag-to-rearrange node vs click-to-focus
    let nodeDragged = false;
    g.addEventListener("mousedown", (e) => {
      e.stopPropagation();
      nodeDragged = false;
      const startX = e.clientX, startY = e.clientY;
      const origX = pos[s].x, origY = pos[s].y;
      function onMove(ev) {
        const dx = (ev.clientX - startX) / scale;
        const dy = (ev.clientY - startY) / scale;
        if (Math.hypot(dx, dy) > 3) nodeDragged = true;
        if (nodeDragged) {
          pos[s] = { x: origX + dx, y: origY + dy };
          renderGraph();
          reapplyFocus();
        }
      }
      function onUp() {
        window.removeEventListener("mousemove", onMove);
        window.removeEventListener("mouseup", onUp);
        if (!nodeDragged) focusState(s);
      }
      window.addEventListener("mousemove", onMove);
      window.addEventListener("mouseup", onUp);
    });

    nodesLayer.appendChild(g);
    nodeEls[s] = g;
  });
}

|}

(* The script: pan, zoom, fit and the toolbar buttons *)
let script_pan_zoom =
  {|// Pan & Zoom
let tx = 0, ty = 0, scale = 1;
function applyTransform() {
  viewport.setAttribute("transform", `translate(${tx}, ${ty}) scale(${scale})`);
}
function fitToScreen() {
  const r = wrap.getBoundingClientRect();
  const bb = viewport.getBBox();
  if (!bb.width || !bb.height) return;
  const pad = 70;
  scale = Math.min((r.width - pad) / bb.width, (r.height - pad) / bb.height, 1.35);
  tx = (r.width - bb.width * scale) / 2 - bb.x * scale;
  ty = (r.height - bb.height * scale) / 2 - bb.y * scale;
  applyTransform();
}

let panning = false, panX = 0, panY = 0;
wrap.addEventListener("mousedown", (e) => { panning = true; panX = e.clientX - tx; panY = e.clientY - ty; });
window.addEventListener("mousemove", (e) => { if (!panning) return; tx = e.clientX - panX; ty = e.clientY - panY; applyTransform(); });
window.addEventListener("mouseup", () => { panning = false; });
wrap.addEventListener("wheel", (e) => {
  e.preventDefault();
  const factor = e.deltaY < 0 ? 1.12 : 0.89;
  const r = wrap.getBoundingClientRect();
  const mx = e.clientX - r.left, my = e.clientY - r.top;
  tx = mx - (mx - tx) * factor;
  ty = my - (my - ty) * factor;
  scale = Math.max(0.2, Math.min(4, scale * factor));
  applyTransform();
}, { passive: false });

document.getElementById("zoom-in").onclick = () => { scale = Math.min(4, scale * 1.2); applyTransform(); };
document.getElementById("zoom-out").onclick = () => { scale = Math.max(0.2, scale / 1.2); applyTransform(); };
document.getElementById("fit").onclick = fitToScreen;
document.getElementById("reset").onclick = resetFocus;
wrap.addEventListener("click", resetFocus);

document.getElementById("layout-toggle").onclick = (e) => {
  if (layoutMode === "layered") {
    layoutMode = "circle";
    e.target.textContent = "Layout: Circle";
    computeCircularLayout();
  } else {
    layoutMode = "layered";
    e.target.textContent = "Layout: Layered";
    computeLayeredLayout();
  }
  renderGraph();
  reapplyFocus();
  fitToScreen();
};

document.getElementById("theme-toggle").onclick = (e) => {
  document.body.classList.toggle("light");
  const isLight = document.body.classList.contains("light");
  e.target.textContent = isLight ? "Theme: Light" : "Theme: Dark";
  renderGraph();
  reapplyFocus();
};

function clearDim() {
  Object.values(nodeEls).forEach((g) => g.classList.remove("dimmed"));
  edgeItems.forEach(({ g }) => g.classList.remove("dimmed"));
}

function reapplyFocus() {
  if (!activeFocus) return;
  if (activeFocus.type === "state") focusState(activeFocus.name);
  else if (activeFocus.type === "edge") focusTransition(activeFocus.idx);
}

|}

(* The script: the inspector panel, focus and search *)
let script_inspector =
  {|// The initial declaration, as an inspector card
function initialCard() {
  const where = SPEC.initial.where === null ? "" : `<div class="code">where ${escapeHtml(SPEC.initial.where)}</div>`;
  return `<div class="card"><span class="rule-id">[initial] ${SPEC.initial.state}</span>${where}<div class="hint">and every invariant of ${SPEC.initial.state}; Set and Map fields start empty${SPEC.enums.length ? ", except maps keyed by an enum" : ""}</div></div>`;
}

function renderOverview() {
  const fieldsHtml = SPEC.fields.map((f) => `<div class="card"><span class="rule-id">${f.name}</span><div class="code">${f.type}</div></div>`).join("");
  const enumsHtml = SPEC.enums.map((e) => `<div class="card"><span class="rule-id">${escapeHtml(e.name)}</span><div class="code">${e.values.map((v) => escapeHtml(e.name + "::" + v)).join(", ")}</div></div>`).join("");
  const defsHtml = SPEC.definitions.map((d) => `<div class="card"><span class="rule-id">${escapeHtml(d.signature)}</span><div class="code">${escapeHtml(d.expr)}</div></div>`).join("");
  const invHtml = SPEC.invariants.filter((i) => i.state === null).map((i) => `<div class="card"><span class="rule-id">[${i.id}]</span><div class="code">${escapeHtml(i.expr)}</div></div>`).join("");
  inspector.innerHTML = `<h2>${SPEC.domain} (${SPEC.entity})</h2>
    <p class="hint">Drag any state node to rearrange. Click any state or transition pill to focus and inspect rules. Scroll to zoom, drag background to pan.</p>
    <h3>Initial State</h3>${initialCard()}
    <h3>Entity Fields</h3>${fieldsHtml}
    ${enumsHtml ? `<h3>Enums</h3>${enumsHtml}` : ""}
    ${defsHtml ? `<h3>Definitions</h3>${defsHtml}` : ""}
    ${invHtml ? `<h3>Global Invariants</h3>${invHtml}` : ""}`;
}

function resetFocus() { activeFocus = null; clearDim(); renderOverview(); }

function focusState(s) {
  activeFocus = { type: "state", name: s };
  clearDim();
  const connected = new Set([s]);
  edgeItems.forEach(({ g, t }) => {
    if (t.from === s || t.to === s) { connected.add(t.from); connected.add(t.to); }
    else g.classList.add("dimmed");
  });
  Object.entries(nodeEls).forEach(([name, g]) => { if (!connected.has(name)) g.classList.add("dimmed"); });

  const invs = SPEC.invariants.filter((i) => i.state === s);
  const forbids = SPEC.forbids.filter((f) => f.state === s);
  const out = SPEC.transitions.filter((t) => t.from === s);
  const inc = SPEC.transitions.filter((t) => t.to === s && t.from !== s);
  const declines = SPEC.declines.filter((d) => d.from.includes(s));
  inspector.innerHTML = `<h2>State: ${s}</h2>
    ${s === SPEC.initial.state ? `<h3>Initial State</h3>${initialCard()}` : ""}
    <h3>State Invariants (${invs.length})</h3>
    ${invs.length ? invs.map((i) => `<div class="card"><span class="rule-id">[${i.id}]</span><div class="code">${escapeHtml(i.expr)}</div></div>`).join("") : '<p class="hint">None</p>'}
    <h3>Forbidden Side Effects (${forbids.length})</h3>
    ${forbids.length ? forbids.map((f) => `<div class="card forbid"><span class="rule-id">[${f.id}]</span><div class="code">Never emit: ${f.commands.join(", ")}</div></div>`).join("") : '<p class="hint">None</p>'}
    <h3>Transitions From ${s} (${out.length})</h3>
    ${out.map((t) => `<div class="card"><span class="rule-id">[${t.id}] ${t.event}(${t.params}) → ${t.to}</span><div class="code">if ${escapeHtml(t.guard)}</div></div>`).join("") || '<p class="hint">Terminal state</p>'}
    <h3>Incoming Transitions (${inc.length})</h3>
    ${inc.map((t) => `<div class="card"><span class="rule-id">[${t.id}] ${t.from} → ${t.event}(${t.params})</span></div>`).join("") || '<p class="hint">None</p>'}
    <h3>Rejected &amp; Ignored Inputs (${declines.length})</h3>
    ${declines.map((d) => `<div class="card decline"><span class="rule-id">[${d.id}] ${d.event}(${d.params}) ${d.kind}</span><div class="code">if ${escapeHtml(d.guard)}</div><div class="hint">${escapeHtml(d.reason)}</div></div>`).join("") || '<p class="hint">None</p>'}`;
}

function focusTransition(idx) {
  activeFocus = { type: "edge", idx };
  clearDim();
  const item = edgeItems.find((e) => e.idx === idx);
  if (!item) return;
  const { t } = item;
  edgeItems.forEach(({ g, idx: i }) => { if (i !== idx) g.classList.add("dimmed"); });
  Object.entries(nodeEls).forEach(([name, g]) => { if (name !== t.from && name !== t.to) g.classList.add("dimmed"); });
  inspector.innerHTML = `<h2>[${t.id}] ${t.event}(${t.params})</h2>
    <div class="card"><span class="rule-id">Transition</span><div class="code">${t.from} → ${t.to}</div></div>
    <h3>Guard</h3><div class="card"><div class="code">${escapeHtml(t.guard)}</div></div>
    <h3>State Updates</h3>${t.updates.length ? t.updates.map((u) => `<div class="card"><div class="code">${u}</div></div>`).join("") : '<p class="hint">None</p>'}
    <h3>Emitted Commands</h3>${t.commands.length ? t.commands.map((c) => `<div class="card"><div class="code">${c}</div></div>`).join("") : '<p class="hint">None</p>'}`;
}

document.getElementById("search").addEventListener("input", (e) => {
  const q = e.target.value.trim().toLowerCase();
  if (!q) { resetFocus(); return; }
  clearDim();
  const matchedStates = new Set();
  edgeItems.forEach(({ g, t }) => {
    const hay = `${t.id} ${t.event} ${t.from} ${t.to} ${t.guard} ${t.commands.join(" ")}`.toLowerCase();
    if (hay.includes(q)) { matchedStates.add(t.from); matchedStates.add(t.to); }
    else g.classList.add("dimmed");
  });
  Object.entries(nodeEls).forEach(([name, g]) => {
    if (!name.toLowerCase().includes(q) && !matchedStates.has(name)) g.classList.add("dimmed");
  });
});

|}

(* The script: SVG and PNG export, and start-up *)
let script_export =
  {|// Export SVG & PNG snapshots
function buildCleanSvgString() {
  const bb = viewport.getBBox();
  const pad = 44;
  const clone = svg.cloneNode(true);
  const w = Math.ceil(bb.width + pad * 2);
  const h = Math.ceil(bb.height + pad * 2);
  clone.setAttribute("viewBox", `${bb.x - pad} ${bb.y - pad} ${w} ${h}`);
  clone.setAttribute("width", String(w));
  clone.setAttribute("height", String(h));
  clone.querySelector("#viewport").removeAttribute("transform");
  const bg = el("rect", { x: bb.x - pad, y: bb.y - pad, width: w, height: h, fill: cssVar("--bg") || "#0f172a" });
  clone.insertBefore(bg, clone.firstChild);
  return { svgStr: new XMLSerializer().serializeToString(clone), w, h };
}

document.getElementById("export-svg").onclick = () => {
  const { svgStr } = buildCleanSvgString();
  const blob = new Blob([svgStr], { type: "image/svg+xml;charset=utf-8" });
  const a = document.createElement("a");
  a.href = URL.createObjectURL(blob);
  a.download = `${SPEC.domain.toLowerCase()}.svg`;
  a.click();
};

document.getElementById("export-png").onclick = () => {
  const { svgStr, w, h } = buildCleanSvgString();
  const img = new Image();
  const url = URL.createObjectURL(new Blob([svgStr], { type: "image/svg+xml;charset=utf-8" }));
  img.onload = () => {
    const scale2x = 2;
    const canvas = document.createElement("canvas");
    canvas.width = w * scale2x;
    canvas.height = h * scale2x;
    const ctx = canvas.getContext("2d");
    ctx.scale(scale2x, scale2x);
    ctx.drawImage(img, 0, 0);
    URL.revokeObjectURL(url);
    const a = document.createElement("a");
    a.href = canvas.toDataURL("image/png");
    a.download = `${SPEC.domain.toLowerCase()}.png`;
    a.click();
  };
  img.src = url;
};

renderGraph();
renderOverview();
setTimeout(fitToScreen, 0);
</script>
</body>
</html>
|}

let generate_html (spec : spec) : string =
  (* Spec text (reasons, string literals) must not end the <script> *)
  let json_data =
    Yojson.Basic.to_string (Viz_data.spec_to_json spec)
    |> String.split_on_char '/' |> String.concat "\\/"
  in
  String.concat ""
    [
      page_open;
      spec.domain;
      page_style;
      page_markup;
      "const SPEC = ";
      json_data;
      ";\n";
      script_prelude;
      script_layout;
      script_svg_setup;
      script_graph;
      script_pan_zoom;
      script_inspector;
      script_export;
    ]
