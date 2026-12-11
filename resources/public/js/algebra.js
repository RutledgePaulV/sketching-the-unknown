// Set algebra: two sketches combined, each answer next to the exact one from the data.

import {app, esc, fmt, getJSON, ident, pct, start} from "./common.js";

const control = id => document.getElementById(id);

export async function compare(a, aSide, b, bSide) {
  control("algebra-a").value = ident(a);
  control("algebra-a-side").value = aSide;
  control("algebra-b").value = ident(b);
  control("algebra-b-side").value = bSide;
  const c = await getJSON("/api/compare", {"a": ident(a), "a-side": aSide, "b": ident(b), "b-side": bSide});
  const rows = [["A", c.a], ["B", c.b], ["A ∪ B", c.union], ["A ∩ B", c.intersection],
                ["A − B", c["a-minus-b"]], ["B − A", c["b-minus-a"]]].map(([name, s]) => {
    const error = s.exact ? (s.estimate - s.exact) / s.exact : 0;
    const inside = s.lower <= s.exact && s.exact <= s.upper;
    return `<tr><td><b>${name}</b></td>
      <td class="num">${fmt(s.estimate)}</td>
      <td class="num muted">${fmt(s.lower)}–${fmt(s.upper)}</td>
      <td class="num">${fmt(s.exact)}</td>
      <td class="num">${s.exact ? pct(error) : "—"}</td>
      <td>${inside ? "inside" : "<b>outside</b>"}</td></tr>`;
  }).join("");
  control("algebra-results").innerHTML = `<table style="max-width:820px">
    <tr><th></th><th class="num">Estimate</th><th class="num">95% interval</th><th class="num">Exact</th><th class="num">Error</th><th>Exact vs interval</th></tr>
    ${rows}</table>`;
}

export function init() {
  const options = app.schema.attributes.map(a => `<option>${esc(ident(a.ident))}</option>`).join("");
  control("algebra-a").innerHTML = options;
  control("algebra-b").innerHTML = options;
  const [a, aSide, b, bSide] = start().compare;
  control("algebra-a").value = a;
  control("algebra-a-side").value = aSide;
  control("algebra-b").value = b;
  control("algebra-b-side").value = bSide;
  control("algebra-compare").addEventListener("click", () =>
    compare(control("algebra-a").value, control("algebra-a-side").value, control("algebra-b").value, control("algebra-b-side").value));
}

// The first time the tab opens, it compares the database's starting pair.
export function shown() {
  if (!control("algebra-results").innerHTML) compare(...start().compare);
}
