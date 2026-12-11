// Explore: search for a value, then grow a graph of the entities linked to it.
//
// The search is a node joined to every entity holding the term. Clicking an entity adds
// its neighborhood: the entities it refers to, those referring to it and those sharing a
// value with it, up to PER_GROUP of each type and relation. Every entity sits in the box of
// its type.

import {color, esc, fmt, getJSON, ident, short, start, STEPS, stepText} from "./common.js";

const SEARCH = "search";
const PER_GROUP = 12;

const RELATIONS = {
  match: {glyph: "∋", color: "#888"},
  in:    {glyph: "←", color: "#5b7bb4"},
  out:   {glyph: "→", color: "#2f8f86"},
  value: {glyph: "=", color: "#d9962b"}
};

const state = {
  fold: false,
  term: null,
  results: [],
  expanded: [],         // entity ids, in the order they were expanded
  selected: null,
  nodes: new Map(),     // entity id → {id, type, label, detail}
  hoods: new Map(),     // neighborhood key → neighborhood
  edges: new Map()      // edge id → edge, with the datom pairs behind it
};

let graph;

const label = id => id === SEARCH ? `"${state.term}"` : state.nodes.get(id)?.label ?? String(id);
const typeOf = id => state.nodes.get(id)?.type;

const control = id => document.getElementById(id);
const maxMatches = () => STEPS[control("explore-max-matches").value];

function setMaxMatches(n) {
  control("explore-max-matches").value = STEPS.indexOf(n);
  control("explore-max-matches-out").textContent = stepText(n);
}

// ---- search

// The search results as rows, one per type of entity holding the term.
function searchRows() {
  const byType = new Map();
  for (const result of state.results.filter(r => r.total > 0)) {
    const type = result.entities[0].type;
    if (!byType.has(type)) byType.set(type, []);
    byType.get(type).push(result);
  }
  return [...byType].map(([type, found]) => ({
    key: `${type}|match`,
    type,
    relation: "match",
    total: found.reduce((sum, r) => sum + r.total, 0),
    entities: [...new Set(found.flatMap(r => r.entities.map(n => n.id)))],
    links: found.map(r => ({
      relation: "match",
      attribute: r.attribute,
      total: r.total,
      matches: r.entities.map(n => ({entity: n.id, value: state.term}))
    }))
  }));
}

async function search(term) {
  control("search-term").value = term;
  state.results = await getJSON("/api/search", {q: term, fold: state.fold});
  for (const r of state.results) for (const n of r.entities) state.nodes.set(n.id, n);
  state.term = term;
  state.expanded = [];
  state.selected = null;
  graph.elements().remove();
  draw();
}

// ---- neighborhoods

const hoodKey = id => `${id}|${state.fold}|${maxMatches()}`;
const hood = id => state.hoods.get(hoodKey(id));

// Fetches the neighborhood of `id` and returns its center, which is `id`'s document when
// folded.
async function fetchHood(id) {
  if (!hood(id)) {
    const params = {e: id, fold: state.fold};
    if (isFinite(maxMatches())) params["max-matches"] = maxMatches();
    const n = await getJSON("/api/neighborhood", params);
    for (const node of n.nodes) state.nodes.set(node.id, node);
    state.hoods.set(hoodKey(id), n);
    state.hoods.set(hoodKey(n.center.id), n);
  }
  return hood(id).center.id;
}

// The rows around `from`, the search or an expanded entity: one per type and relation.
const rowsOf = from => from === SEARCH ? searchRows()
  : hood(from).groups.map(g => ({key: `${g.type}|${g.relation}`, ...g}));

// The places links start from: the search, then every expanded entity.
const sources = () => [SEARCH, ...state.expanded];

async function expand(id) {
  const center = await fetchHood(id);
  if (!state.expanded.includes(center)) state.expanded.push(center);
  state.selected = center;
  draw();
}

// ---- the graph

// Every entity on the graph, and the links between them. Each source shows up to
// PER_GROUP entities of each row; expanded and selected entities are always shown.
function model() {
  const pinned = new Set([...state.expanded, state.selected].filter(x => x != null && x !== SEARCH));
  const shown = new Set(pinned);
  for (const from of sources()) {
    for (const row of rowsOf(from)) for (const id of row.entities.slice(0, PER_GROUP)) shown.add(id);
  }
  const edges = new Map();
  const add = (source, target, relation, text, pair) => {
    const key = relation === "value" ? [source, target].sort().join("=") : `${source}${relation === "out" ? ">" : "<"}${target}`;
    if (!edges.has(key)) edges.set(key, {key, source, target, relation, texts: new Set(), pairs: new Map()});
    const edge = edges.get(key);
    const [left, right] = pair.left.entity === edge.source ? [pair.left, pair.right] : [pair.right, pair.left];
    edge.texts.add(text);
    edge.pairs.set(JSON.stringify([left, right]), {left, right});
  };
  const side = (entity, attribute, value) => ({entity, attribute, value});
  for (const from of sources()) {
    for (const row of rowsOf(from)) {
      for (const link of row.links) {
        for (const m of link.matches.filter(m => shown.has(m.entity) && m.entity !== from)) {
          const theirs = within(link.attribute, row.type);
          if (link.relation === "in") {
            add(m.entity, from, "in", theirs, {left: side(m.entity, theirs, from), right: side(from, "db/id", from)});
          } else if (link.relation === "out") {
            const mine = within(link.attribute, typeOf(from));
            add(from, m.entity, "out", mine, {left: side(from, mine, m.entity), right: side(m.entity, "db/id", m.entity)});
          } else if (link.relation === "value") {
            add(from, m.entity, "value", m.value, {left: side(from, within(link.via, typeOf(from)), m.value), right: side(m.entity, theirs, m.value)});
          } else {
            add(from, m.entity, "match", m.value, {left: side(from, "term", m.value), right: side(m.entity, theirs, m.value)});
          }
        }
      }
    }
  }
  return {shown, edges: [...edges.values()]};
}

const clusterId = type => `type:${type}`;

function elements({shown, edges}) {
  const types = new Set([...shown].map(typeOf));
  return [
    {group: "nodes", data: {id: SEARCH, label: label(SEARCH)}, classes: "search"},
    ...[...types].map(type => ({group: "nodes", data: {id: clusterId(type), label: short(type), color: color(type)}, classes: "cluster"})),
    ...[...shown].map(id => ({group: "nodes", data: {id: String(id), entity: id, label: label(id), parent: clusterId(typeOf(id)), color: color(typeOf(id))}, classes: "entity"})),
    ...edges.map(e => ({group: "edges", data: {
      id: e.key, source: String(e.source), target: String(e.target), relation: e.relation,
      label: [...e.texts].join("\n"), shared: e.texts.size, color: RELATIONS[e.relation].color
    }}))
  ];
}

// Brings the graph in line with the model, placing each new entity next to an entity it
// links to, then lets the layout settle them.
function sync() {
  const now = model();
  state.edges = new Map(now.edges.map(e => [e.key, e]));
  const wanted = elements(now);
  const ids = new Set(wanted.map(e => e.data.id));
  graph.elements().filter(e => !ids.has(e.id())).remove();
  const fresh = wanted.filter(e => graph.getElementById(e.data.id).empty());
  const first = graph.nodes().empty();
  const anchor = id => {
    const edge = wanted.find(e => e.group === "edges" && (e.data.source === id || e.data.target === id)
      && !graph.getElementById(e.data.source === id ? e.data.target : e.data.source).empty());
    if (!edge) return null;
    return graph.getElementById(edge.data.source === id ? edge.data.target : edge.data.source).position();
  };
  graph.add(fresh.map(e => {
    const at = e.group === "nodes" && anchor(e.data.id);
    return at ? {...e, position: {x: at.x + Math.random() * 60 - 30, y: at.y + Math.random() * 60 - 30}} : e;
  }));
  for (const {data: {id, label, shared}} of wanted) graph.getElementById(id).data({label, shared});
  if (fresh.length) graph.layout({...layout, randomize: first, animate: !first}).run();
}

// fcose spreads the nodes by force, keeping each type's entities together in its box and
// counting labels in each node's size.
const layout = {name: "fcose", quality: "proof", nodeDimensionsIncludeLabels: true,
  nodeSeparation: 60, nodeRepulsion: () => 8000, idealEdgeLength: () => 90, edgeElasticity: () => 0.3,
  nestingFactor: 0.1, gravity: 0.25, gravityCompound: 1.0, gravityRangeCompound: 1.5,
  animationDuration: 600, padding: 30};

const style = [
  {selector: "node.entity", style: {
    "background-color": "data(color)", width: 16, height: 16, label: "data(label)",
    "font-size": 10, color: "#333", "text-valign": "bottom", "text-margin-y": 3,
    "text-wrap": "ellipsis", "text-max-width": 120
  }},
  {selector: "node.cluster", style: {
    "background-color": "data(color)", "background-opacity": 0.07, "border-color": "data(color)",
    "border-width": 1, "border-opacity": 0.6, shape: "round-rectangle", padding: 14,
    label: "data(label)", "font-size": 12, "font-weight": 600, color: "data(color)",
    "text-valign": "top", "text-halign": "center", "text-margin-y": -4
  }},
  {selector: "node.search", style: {
    shape: "diamond", "background-color": "#222", width: 22, height: 22, label: "data(label)",
    "font-size": 12, "font-weight": 700, "text-valign": "bottom", "text-margin-y": 4
  }},
  {selector: "node.expanded", style: {"border-width": 3, "border-color": "#222"}},
  {selector: "node.selected", style: {"overlay-color": "#2f8f86", "overlay-opacity": 0.25, "overlay-padding": 6, "font-weight": 700, "z-index": 10}},
  {selector: "edge", style: {
    width: "mapData(shared, 1, 6, 1.2, 7)", "line-color": "data(color)", "target-arrow-color": "data(color)", opacity: 0.55,
    "curve-style": "bezier", "font-size": 9, "text-wrap": "wrap", color: "#555",
    "text-background-color": "#fff", "text-background-opacity": 0.85, "text-background-padding": 2
  }},
  {selector: "edge[relation = 'in'], edge[relation = 'out']", style: {"target-arrow-shape": "triangle", "arrow-scale": 0.8}},
  {selector: "edge[relation = 'value']", style: {"line-style": "dashed"}},
  {selector: "edge[relation = 'match']", style: {"line-style": "dotted"}},
  {selector: "edge.near", style: {opacity: 1, "z-index": 9}},
  {selector: ".faded", style: {opacity: 0.2}},
  {selector: "edge.hovered", style: {label: "data(label)", opacity: 1, "z-index": 11}}
];

// Marks expanded entities, and shows the selected one with its links and neighbors in
// full.
function highlight() {
  graph.elements().removeClass("expanded selected near faded");
  for (const id of state.expanded) graph.getElementById(String(id)).addClass("expanded");
  if (state.selected == null) return;
  const node = graph.getElementById(String(state.selected));
  node.addClass("selected");
  node.connectedEdges().addClass("near");
  const near = node.closedNeighborhood().union(node.closedNeighborhood().parents());
  graph.elements().not(near).not(".cluster").addClass("faded");
}

function select(id) {
  control("explore-edge").hidden = true;
  state.selected = id;
  highlight();
}

function draw() {
  sync();
  highlight();
  drawSummary();
}

// ---- links

// `attribute` named from inside `type`: :aws.ec2.instance.network-interfaces.groups/group-name
// is network-interfaces.groups/group-name on an aws.ec2.instance, and group-name on the
// groups themselves.
function within(attribute, type) {
  const [ns, name] = attribute.replace(/^:/, "").split("/");
  if (ns === type) return name;
  if (type && ns.startsWith(`${type}.`)) return `${ns.slice(type.length + 1)}/${name}`;
  return ident(attribute);
}

// Every row, from every source, that holds entity `id`.
const rowsHolding = id => sources().flatMap(from =>
  from === id ? [] : rowsOf(from).filter(row => row.entities.includes(id)).map(row => ({from, row})));

// What the search found, and what the sketches spared it from reading.
function drawSummary() {
  const ruledOut = state.results.filter(r => r.membership === "absent").length;
  const rows = searchRows();
  const total = rows.reduce((sum, r) => sum + r.total, 0);
  control("explore-summary").innerHTML = `<b>"${esc(state.term)}"</b> is on ${fmt(total)} entities of
    ${rows.length} types · sketches ruled out ${fmt(ruledOut)} of ${fmt(state.results.length)} attributes`;
}

// The datoms behind an edge, side by side: each row is one link, the left entity's
// attribute and value against the right entity's. A ref's value is the entity it names.
function showEdge(key, at) {
  const edge = state.edges.get(key);
  const value = v => typeof v === "number" ? `${esc(label(v))} <span class="muted">${v}</span>` : esc(v);
  const cell = s => `<td><code>${esc(s.attribute)}</code></td><td>${value(s.value)}</td>`;
  const box = control("explore-edge");
  box.innerHTML = `<table>
    <tr><th colspan="2">${esc(label(edge.source))}</th><th colspan="2">${esc(label(edge.target))}</th></tr>
    ${[...edge.pairs.values()].map(p => `<tr>${cell(p.left)}${cell(p.right)}</tr>`).join("")}</table>`;
  box.hidden = false;
  const room = box.parentElement;
  box.style.left = `${Math.max(0, Math.min(at.x + 12, room.clientWidth - box.offsetWidth - 8))}px`;
  box.style.top = `${Math.max(0, Math.min(at.y + 12, room.clientHeight - box.offsetHeight - 8))}px`;
}

// ---- JSON

// `data` without :db/id. A ref to an entity outside the document reads as its id.
function withoutIds(data) {
  if (Array.isArray(data)) return data.map(withoutIds);
  if (data === null || typeof data !== "object") return data;
  const keys = Object.keys(data);
  if (keys.length === 1 && keys[0] === "db/id") return data["db/id"];
  return Object.fromEntries(keys.filter(k => k !== "db/id").map(k => [k, withoutIds(data[k])]));
}

// `data` pretty-printed as HTML. `marked` holds attributes, and attribute=value pairs, to
// highlight.
function jsonHtml(data, marked, indent = "", key = null) {
  const inner = indent + "  ";
  const text = v => typeof v === "string" ? v : JSON.stringify(v);
  const hit = (k, v) => marked.has(k) || marked.has(`${k}=${text(v)}`);
  if (Array.isArray(data)) {
    if (!data.length) return "[]";
    return `[\n${data.map(v => inner + jsonHtml(v, marked, inner, key)).join(",\n")}\n${indent}]`;
  }
  if (data !== null && typeof data === "object") {
    const entries = Object.entries(data);
    if (!entries.length) return "{}";
    return `{\n${entries.map(([k, v]) => {
      const name = esc(JSON.stringify(k));
      const shown = [v].flat().some(x => hit(k, x));
      return `${inner}${shown ? `<mark>${name}</mark>` : name}: ${jsonHtml(v, marked, inner, k)}`;
    }).join(",\n")}\n${indent}}`;
  }
  const printed = esc(JSON.stringify(data));
  return key != null && hit(key, data) ? `<mark>${printed}</mark>` : printed;
}

// Shows entity `id` as Datomic pulls it, with the datoms that link it to the graph
// highlighted.
async function showJson(id) {
  const data = withoutIds(await getJSON("/api/entity", {e: id}));
  const links = rowsHolding(id).flatMap(({row}) =>
    row.links.flatMap(link => link.matches.filter(m => m.entity === id).map(m => ({link, m}))));
  const marked = new Set(links
    .filter(({link}) => link.relation !== "out")
    .map(({link, m}) => link.relation === "in" ? link.attribute : `${link.attribute}=${m.value}`));
  const values = [...new Set(links.map(({link, m}) => m.value ?? `${RELATIONS[link.relation].glyph} ${ident(link.attribute)}`))];
  control("json-title").textContent = `${label(id)} · entity ${id}`;
  control("json-matches").innerHTML = values.length ? `Linked on ${values.map(v => `<mark>${esc(v)}</mark>`).join(" ")}` : "";
  control("json-body").innerHTML = jsonHtml(data, marked);
  control("json").hidden = false;
}

// ---- tab

export function init() {
  state.fold = start().fold;
  setMaxMatches(start().maxMatches);
  control("search-term").value = start().search;

  graph = cytoscape({container: control("explore-graph"), style, wheelSensitivity: 0.3});
  graph.on("onetap", "node.entity", e => expand(e.target.data("entity")));
  graph.on("tap", "node.search", () => select(SEARCH));
  graph.on("dbltap", "node.entity", e => showJson(e.target.data("entity")));
  graph.on("mouseover", "edge", e => e.target.addClass("hovered"));
  graph.on("mouseout", "edge", e => e.target.removeClass("hovered"));
  graph.on("tap", "edge", e => showEdge(e.target.id(), e.renderedPosition));
  graph.on("tap", e => { if (e.target === graph) select(null); });
  graph.on("pan zoom", () => { control("explore-edge").hidden = true; });

  control("search").addEventListener("submit", e => {
    e.preventDefault();
    search(control("search-term").value);
  });
  control("explore-max-matches").addEventListener("input", () => setMaxMatches(maxMatches()));
  control("explore-max-matches").addEventListener("change", async () => {
    await Promise.all(state.expanded.map(fetchHood));
    draw();
  });

  control("json").addEventListener("click", e => {
    if (e.target.id === "json" || e.target.closest("[data-close]")) control("json").hidden = true;
  });
  document.addEventListener("keydown", e => {
    if (e.key === "Escape") control("json").hidden = control("explore-edge").hidden = true;
  });
}

export function shown() {
  graph.resize();
  if (state.term == null) search(control("search-term").value);
}
