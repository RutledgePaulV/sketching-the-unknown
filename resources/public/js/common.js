// What every tab shares: the database being browsed, its implicit schema, and formatting.

export const app = {
  database: new URLSearchParams(location.search).get("db") ?? "mbrainz",
  schema: null
};

// Where each database starts: the Explore search, the matches allowed per shared value, the
// schema graph's first type and the Set algebra pair.
export const STARTS = {
  mbrainz: {
    search: "John Lennon",
    fold: false,
    maxMatches: 10,
    type: "artist",
    compare: [":release/artists", "values", ":artist/name", "entities"]
  },
  aws: {
    search: "54.218.85.16",
    fold: true,
    maxMatches: 3,
    type: "aws.ec2.instance",
    compare: [":aws.iam.role.assume-role-policy-document.statement.principal/aws", "values", ":aws.iam.role/arn", "values"]
  }
};

export const start = () => STARTS[app.database] ?? STARTS.mbrainz;

export function getJSON(path, params = {}) {
  const query = new URLSearchParams({...params, db: app.database});
  return fetch(`${path}?${query}`).then(r => r.json());
}

export async function loadSchema() {
  app.schema = await getJSON("/api/schema");
  document.getElementById("basis").textContent = `t ${app.schema["basis-t"]} · ${fmt(app.schema.attributes.length)} sketched attributes`;
}

// ---- formatting

const counts = new Intl.NumberFormat("en-US", {maximumFractionDigits: 0});
const percents = new Intl.NumberFormat("en-US", {style: "percent", maximumFractionDigits: 1});

export const fmt = n => counts.format(n);
export const pct = n => percents.format(n);

export const esc = text => String(text).replace(/[&<>"]/g, c => ({"&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;"})[c]);

// Text that wraps only after its separators, so an attribute or ARN breaks between parts.
export const breakable = text => esc(text).replace(/([./:])/g, "$1<wbr>");

// An attribute as Datomic prints it: :aws.ec2.instance/instance-id.
export const ident = a => a.startsWith(":") ? a : `:${a}`;

// A type name without the aws. prefix every AWS type shares.
export const short = type => type.replace(/^aws\./, "");


// Each type keeps one color across every tab.
const palette = ["#4e79a7", "#f28e2b", "#e15759", "#76b7b2", "#59a14f", "#edc948", "#b07aa1", "#ff9da7", "#9c755f", "#bab0ac"];
const colors = new Map();

export function color(type) {
  if (!colors.has(type)) colors.set(type, palette[colors.size % palette.length]);
  return colors.get(type);
}

export const typeBadge = type => `<span class="badge" style="background:${color(type)}">${esc(short(type))}</span>`;

// ---- thresholds

// The steps of every "at most N" slider.
export const STEPS = [1, 3, 10, 30, 100, 300, 1000, Infinity];
export const stepText = n => isFinite(n) ? fmt(n) : "any number of";

// ---- tabs

export function showTab(name) {
  document.querySelector(`nav button[data-tab=${name}]`).click();
}
