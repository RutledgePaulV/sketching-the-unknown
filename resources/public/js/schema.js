// Implicit schema: the types the sketches found, as a graph. An arrow is a reference, an
// attribute whose values are entities of the type it points at. A dashed line is a pair of
// attributes whose value sketches overlap. Where the database's start folds, each nested
// JSON part is drawn as the document that holds it.

import {app, color, esc, fmt, pct, short, start, STEPS, stepText} from "./common.js";

let graph = null;
let selected = null;

const control = id => document.getElementById(id);

// The type a type is drawn as: its document when folding, otherwise itself.
function shownAs(name) {
  if (!start().fold) return name;
  return app.schema.types.find(t => t.name === name)?.document ?? name;
}

const shownTypes = () => app.schema.types.filter(t => shownAs(t.name) === t.name);

function filters() {
  return {
    refs: control("schema-refs").checked,
    values: control("schema-values").checked,
    share: control("schema-share").value / 100,
    perValue: STEPS[control("schema-per-value").value],
    match: control("schema-match").value.trim().toLowerCase()
  };
}

// The connections between types that pass the filters, one per pair of types and kind,
// each with the attributes behind it: {text, share, jaccard, common}.
function connections(f) {
  const attributes = new Map(app.schema.attributes.map(a => [a.ident, a]));
  const typeOf = ident => shownAs(attributes.get(ident).type);
  const found = new Map();
  const add = (source, target, kind, pair) => {
    if (!source || !target || source === target) return;
    const key = `${source}|${target}|${kind}`;
    if (!found.has(key)) found.set(key, {source, target, kind, attributes: []});
    found.get(key).attributes.push(pair);
  };
  if (f.refs) {
    for (const r of app.schema.references) add(typeOf(r.attribute), shownAs(r.type), "ref", {text: r.attribute, share: r.share});
  }
  if (f.values) {
    for (const s of app.schema["shared-values"]) {
      const [a, b] = s.attributes;
      // A join is selective when at least one side holds each value on few entities.
      const perValue = Math.min(attributes.get(a)["per-value"], attributes.get(b)["per-value"]);
      if (s.share >= f.share && perValue <= f.perValue) add(typeOf(a), typeOf(b), "value", {text: `${a} = ${b}`, share: s.share, jaccard: s.jaccard, common: s.common});
    }
  }
  const matches = type => !f.match || type.toLowerCase().includes(f.match);
  return [...found.values()].filter(c => matches(c.source) || matches(c.target));
}

function elements() {
  const links = connections(filters());
  const shown = new Set(links.flatMap(c => [c.source, c.target]));
  if (selected) shown.add(selected);
  const nodes = shownTypes().filter(t => shown.has(t.name)).map(t => ({
    data: {
      id: t.name,
      label: short(t.name),
      color: color(t.name),
      size: 16 + 6 * Math.log10(1 + t.entities.estimate) ** 1.5
    }
  }));
  const edges = links.map((c, i) => ({
    data: {
      id: `edge-${i}`,
      source: c.source,
      target: c.target,
      kind: c.kind,
      attributes: c.attributes,
      label: c.attributes.length === 1 ? "1 attribute" : `${c.attributes.length} attributes`
    },
    classes: c.kind
  }));
  return [...nodes, ...edges];
}

const style = [
  {selector: "node", style: {
    "background-color": "data(color)", "width": "data(size)", "height": "data(size)",
    "label": "data(label)", "font-size": 11, "text-valign": "bottom", "text-margin-y": 4,
    "text-outline-color": "#fafafa", "text-outline-width": 2
  }},
  {selector: "node.selected", style: {"border-width": 3, "border-color": "#1a1818", "font-weight": 700}},
  {selector: "edge", style: {
    "width": 1.5, "curve-style": "bezier", "line-color": "#999",
    "target-arrow-shape": "triangle", "target-arrow-color": "#999", "arrow-scale": 0.8,
    "font-size": 9, "color": "#555", "text-rotation": "autorotate",
    "text-background-color": "#fafafa", "text-background-opacity": 1, "text-background-padding": 1
  }},
  {selector: "edge.value", style: {"line-style": "dashed", "line-color": "#d9962b", "target-arrow-shape": "none"}},
  {selector: "edge.near", style: {"label": "data(label)", "width": 2.5}},
  {selector: ".faded", style: {"opacity": 0.15}}
];

// fcose places the nodes spectrally, then spreads them by force with each node's label
// counted in its size, so nodes and labels stay apart.
const layout = {
  name: "fcose",
  quality: "proof",
  randomize: true,
  animate: false,
  nodeDimensionsIncludeLabels: true,
  nodeSeparation: 120,
  nodeRepulsion: () => 20000,
  idealEdgeLength: () => 140,
  edgeElasticity: () => 0.3,
  gravity: 0.15,
  padding: 30
};

function draw() {
  graph?.destroy();
  graph = cytoscape({
    container: control("schema-graph"),
    elements: elements(),
    style,
    layout,
    wheelSensitivity: 0.3
  });
  graph.on("tap", "node", e => select(e.target.id()));
  graph.on("mouseover", "edge", e => showTip(e.target, e.renderedPosition));
  graph.on("mouseout", "edge", () => { control("schema-tip").hidden = true; });
  graph.on("tap", e => { if (e.target === graph) select(null); });
  highlight();
}

// Lists the attributes behind a connection next to the pointer: for shared values, each
// pair with its values in common and their Jaccard index, the common values over the values
// in either; for refs, each attribute with the share of its values that are entities of the
// type it points at.
function showTip(edge, at) {
  const {kind, source, target, attributes} = edge.data();
  const rows = attributes.map(a => kind === "value"
    ? `<div><code>${esc(a.text)}</code> <span class="muted">${fmt(a.common)} in common, Jaccard ${pct(a.jaccard)}</span></div>`
    : `<div><code>${esc(a.text)}</code> <span class="muted">${pct(a.share)} of its values</span></div>`).join("");
  const tip = control("schema-tip");
  const heading = kind === "value" ? `${short(source)} = ${short(target)}` : `${short(source)} → ${short(target)}`;
  tip.innerHTML = `<b>${esc(heading)}</b>${rows}`;
  tip.style.left = `${at.x + 14}px`;
  tip.style.top = `${at.y + 14}px`;
  tip.hidden = false;
}

function select(type) {
  selected = type;
  highlight();
  describe();
}

// Fades everything but the selected type and its connections, and labels those.
function highlight() {
  graph.elements().removeClass("faded near selected");
  if (!selected) return;
  const node = graph.getElementById(selected);
  const near = node.closedNeighborhood();
  graph.elements().not(near).addClass("faded");
  node.addClass("selected");
  node.connectedEdges().addClass("near");
}

// ---- side panel

function connectionList(heading, connections, otherEnd) {
  if (!connections.length) return "";
  const rows = connections.map(c => `<div style="margin:6px 0">
      <a class="link" data-type="${esc(otherEnd(c))}">${esc(short(otherEnd(c)))}</a>
      ${c.attributes.map(a => `<div><code>${esc(a.text)}</code></div>`).join("")}
    </div>`).join("");
  return `<h3>${heading}</h3>${rows}`;
}

function describe() {
  const side = control("schema-side");
  const types = shownTypes();
  const list = `<h3>${fmt(types.length)} types found from sketches</h3><div class="types">${types.map(t => `
      <a class="${t.name === selected ? "here" : ""}" data-type="${esc(t.name)}">
        <span class="badge" style="background:${color(t.name)}">&nbsp;</span> ${esc(short(t.name))}
        <span class="muted">~${fmt(t.entities.estimate)}</span></a>`).join("")}</div>`;
  const type = types.find(t => t.name === selected);
  if (!type) {
    side.innerHTML = `<h2>Implicit schema</h2>
      <p class="muted">Each circle is a type: attributes whose entity sketches contain one another. Arrows are
      refs, found where an attribute's value sketch falls inside a type's entity sketch. Dashed lines join types
      whose attributes' value sketches overlap.${start().fold ? ` Each JSON document is one circle, holding the
      types of its nested objects.` : ""} Click a type to see its attributes.</p>${list}`;
    return;
  }
  // The type's own attributes first, then those of each part it holds.
  const attributes = app.schema.attributes
    .filter(a => shownAs(a.type) === type.name)
    .sort((a, b) => (a.type !== type.name) - (b.type !== type.name) || a.type.localeCompare(b.type) || a.ident.localeCompare(b.ident));
  const links = connections({...filters(), match: ""});
  side.innerHTML = `
    <h2>${esc(short(type.name))}</h2>
    <p class="muted">~${fmt(type.entities.estimate)} entities, labelled by <code>${esc(type.label ?? "their entity id")}</code>.</p>
    <table>
      <tr><th>Attribute</th><th class="num">Entities</th><th class="num">Values</th></tr>
      ${attributes.map(a => `<tr>
        <td><code>${esc(a.ident)}</code><br><span class="muted">${a["value-type"]}${a.indexed ? " · indexed" : ""}</span></td>
        <td class="num">~${fmt(a.entities.estimate)}</td>
        <td class="num">~${fmt(a.values.estimate)}</td></tr>`).join("")}
    </table>
    ${connectionList("Refers to", links.filter(c => c.kind === "ref" && c.source === type.name), c => c.target)}
    ${connectionList("Referred to by", links.filter(c => c.kind === "ref" && c.target === type.name), c => c.source)}
    ${connectionList("Shares values with", links.filter(c => c.kind === "value" && (c.source === type.name || c.target === type.name)),
                     c => c.source === type.name ? c.target : c.source)}
    ${list}`;
}

// ---- tab

export function init() {
  const preferred = start().type;
  selected = shownTypes().some(t => t.name === preferred) ? preferred : null;
  control("schema-share").addEventListener("input", e => { control("schema-share-out").textContent = pct(e.target.value / 100); });
  control("schema-per-value").addEventListener("input", e => { control("schema-per-value-out").textContent = stepText(STEPS[e.target.value]); });
  for (const id of ["schema-refs", "schema-values", "schema-share", "schema-per-value", "schema-match"]) {
    control(id).addEventListener("change", () => { draw(); describe(); });
  }
  control("schema-side").addEventListener("click", e => {
    const link = e.target.closest("[data-type]");
    if (link) select(link.dataset.type);
  });
  describe();
}

export function shown() {
  if (graph) graph.resize();
  else draw();
}
