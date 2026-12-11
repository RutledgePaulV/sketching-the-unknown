// Starts the page: picks the database, reads its implicit schema and opens each tab.

import {app, loadSchema} from "./common.js";
import * as schema from "./schema.js";
import * as explore from "./explore.js";
import * as algebra from "./algebra.js";

const tabs = {schema, explore, algebra};

for (const button of document.querySelectorAll("nav button")) {
  button.addEventListener("click", () => {
    for (const other of document.querySelectorAll("nav button")) other.classList.toggle("active", other === button);
    for (const section of document.querySelectorAll("main section")) section.classList.toggle("active", section.id === button.dataset.tab);
    tabs[button.dataset.tab].shown?.();
  });
}

async function pickDatabase() {
  const names = await fetch("/api/databases").then(r => r.json());
  if (!names.includes(app.database)) app.database = names[0];
  const select = document.getElementById("database");
  select.innerHTML = names.map(name => `<option ${name === app.database ? "selected" : ""}>${name}</option>`).join("");
  select.addEventListener("change", () => { location.search = `?db=${select.value}`; });
  document.title = `Sketching the Unknown · ${app.database}`;
}

await pickDatabase();
await loadSchema();
for (const tab of Object.values(tabs)) tab.init();
schema.shown();
