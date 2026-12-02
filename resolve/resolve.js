// In-browser name resolver: taxastand running under webR.
import { loadManifest, shardCSV } from "./shards.js";

const WEBR_URL = "https://webr.r-wasm.org/v0.6.0/webr.mjs";
const REPOS = ["https://repo.r-wasm.org"];
const $ = (id) => document.getElementById(id);
const enc = new TextEncoder();

let webR, csv = "", manifest = null;
let versionInfo = null; // taxastand version and commit (taxastand-version.json)
let rVersion = "";
let lastRun = null; // what the last successful run used, for the R script

// While a run is going, the status line also shows the time elapsed. webR runs
// in a worker, so the timer keeps ticking while R is busy.
let statusMsg = "";
let runStart = null;
let ticker = null;
const elapsed = () => {
  const s = Math.floor((Date.now() - runStart) / 1000);
  return s < 60 ? `${s} s` : `${Math.floor(s / 60)} min ${s % 60} s`;
};
const showStatus = () => {
  $("status").textContent = runStart === null ? statusMsg : `${statusMsg} (${elapsed()})`;
};
const status = (msg, kind = "secondary") => {
  $("status").className = `alert alert-${kind} py-2`;
  statusMsg = msg;
  showStatus();
};
const startTimer = () => {
  runStart = Date.now();
  ticker = setInterval(showStatus, 1000);
};
const stopTimer = () => {
  clearInterval(ticker);
  const took = runStart === null ? "" : elapsed();
  runStart = null;
  return took;
};

// files next to this script (the page is in articles/, the script in resolve/)
const here = (f) => new URL(f, import.meta.url).href;

async function fetchText(url, what) {
  const res = await fetch(/^https?:/.test(url) ? url : here(url));
  if (!res.ok) throw new Error(`Could not get ${what} (HTTP ${res.status})`);
  return res.text();
}

// Add the taxadb sources listed in the shard manifest to the source menu
async function addTaxadbSources() {
  try {
    manifest = await loadManifest();
  } catch (e) {
    console.warn(e);
    return; // ppg and uploads still work
  }
  const sel = $("source");
  const upload = sel.querySelector('option[value="upload"]');
  for (const [p, m] of Object.entries(manifest.providers)) {
    const o = document.createElement("option");
    o.value = `taxadb:${p}`;
    o.textContent = `${p} \u2013 ${m.title} (${m.upstream_version}; ${m.license})`;
    sel.insertBefore(o, upload);
  }
}

async function init() {
  addTaxadbSources();
  const { WebR } = await import(WEBR_URL);
  webR = new WebR();
  await webR.init();
  status("Installing packages…");
  await webR.installPackages(["assertthat"], { repos: REPOS, quiet: true });
  await webR.evalRVoid("library(assertthat)");
  for (const f of ["taxastand-src.R", "resolve.R"]) {
    await webR.evalRVoid(await fetchText(f, f));
  }
  rVersion = await webR.evalRString("R.version.string");
  try {
    versionInfo = JSON.parse(await fetchText("taxastand-version.json", "version"));
  } catch (e) {
    console.warn(e); // the R script then installs the current version
  }
  $("run").disabled = false;
  status("Ready.", "success");
}

// The reference data for `names`, and what ts_load_ref() needs to load the same
// reference in R: { text, label, ref: { source, version, file, title, license, note } }
async function referenceText(names) {
  const src = $("source").value;
  if (src.startsWith("taxadb:")) {
    const p = src.slice(7);
    const m = manifest.providers[p];
    const res = await shardCSV(p, names, m.letters, status);
    if (res.rows === 0) throw new Error(`None of the genera in your names are in ${m.title}.`);
    // WFO is versioned by its own release; the others by the taxadb snapshot
    const version = p === "wfo" ? m.upstream_version : manifest.taxadb_version;
    return {
      text: res.csv,
      label: `${p} ${m.upstream_version}${p === "wfo" ? "" : ` via taxadb ${manifest.taxadb_version}`}, searched ${res.rows.toLocaleString()} reference names in ${res.genera} genera`,
      ref: {
        source: p, version, title: m.title, license: m.license,
        note: p === "wfo" ? "" : `taxadb snapshot ${manifest.taxadb_version} (${m.title} ${m.upstream_version})`,
      },
    };
  }
  if (src === "ppg") {
    status("Finding the latest PPG release…");
    const rel = JSON.parse(await fetchText("https://api.github.com/repos/pteridogroup/ppg/releases/latest", "PPG release"));
    const tag = rel.tag_name;
    status(`Downloading PPG ${tag}…`);
    return {
      text: await fetchText(`https://raw.githubusercontent.com/pteridogroup/ppg/${tag}/data/ppg.csv`, "PPG data"),
      label: `ppg ${tag}`,
      ref: { source: "ppg", version: tag, title: "Pteridophyte Phylogeny Group classification", license: "CC BY 4.0", note: "" },
    };
  }
  const f = $("ref-file").files[0];
  if (!f) throw new Error("Choose a reference file to upload.");
  return { text: await f.text(), label: f.name, ref: { file: f.name } };
}

async function run() {
  $("run").disabled = true;
  startTimer();
  try {
    const names = $("names").value.trim();
    if (!names) throw new Error("Enter at least one name.");
    // the same rule as read_queries() in resolve.R
    const queries = [...new Set(names.split(/\r?\n/))].filter((q) => q.trim() !== "");
    const manual = manualRows();
    // the reference must include the genera of the manual matches too
    const ref = await referenceText([...queries, ...manual.map((r) => r.match)]);
    await webR.FS.writeFile("/ref.csv", enc.encode(ref.text));
    await webR.FS.writeFile("/q.txt", enc.encode(names + "\n"));
    if (manual.length) {
      await webR.FS.writeFile("/manual.csv", enc.encode(toCSV(["query", "match"], manual.map((r) => [r.query, r.match]))));
    }
    status("Preparing reference…");
    await webR.evalRVoid('ref <- load_reference("/ref.csv")');
    status("Resolving…");
    const md = Math.min(10, Math.max(0, Math.round(Number($("max-dist").value)) || 3));
    const closest = $("closest").checked;
    await webR.evalRVoid(
      `res <- resolve_names("/q.txt", ref, max_dist = ${md}, closest_only = ${closest ? "TRUE" : "FALSE"}` +
        `${manual.length ? ', path_manual = "/manual.csv"' : ""}); write_resolved(res, "/out.csv")`,
    );
    csv = new TextDecoder().decode(await webR.FS.readFile("/out.csv"));
    render(csv);
    lastRun = { queries, manual, maxDist: md, closest, ref: ref.ref, date: new Date() };
    $("download").disabled = false;
    $("download-r").disabled = false;
    const took = stopTimer();
    const n = Math.max(0, csv.trim().split(/\r?\n/).length - 1);
    status(`Done in ${took}: ${n} result row${n === 1 ? "" : "s"} for ${queries.length} name${queries.length === 1 ? "" : "s"} (reference: ${ref.label}).`, "success");
  } catch (e) {
    stopTimer();
    status(e.message || String(e), "danger");
  } finally {
    $("run").disabled = false;
  }
}

// ---- Manual matches -------------------------------------------------------

function addManualRow(query = "", match = "") {
  const tr = document.createElement("tr");
  for (const [v, ph] of [[query, "e.g. Foo bar"], [match, "e.g. Foo bar L."]]) {
    const td = document.createElement("td");
    const input = document.createElement("input");
    input.className = "form-control form-control-sm";
    input.value = v;
    input.placeholder = ph;
    input.addEventListener("input", updateManualCount);
    td.append(input);
    tr.append(td);
  }
  const td = document.createElement("td");
  const del = document.createElement("button");
  del.type = "button";
  del.className = "btn btn-sm btn-link text-danger p-0";
  del.textContent = "remove";
  del.addEventListener("click", () => { tr.remove(); updateManualCount(); });
  td.append(del);
  tr.append(td);
  $("manual").tBodies[0].append(tr);
  updateManualCount();
}

// Rows with both a query and a match
function manualRows() {
  return [...$("manual").tBodies[0].rows]
    .map((tr) => tr.querySelectorAll("input"))
    .map(([q, m]) => ({ query: q.value.trim(), match: m.value.trim() }))
    .filter((r) => r.query && r.match);
}

function updateManualCount() {
  const n = manualRows().length;
  $("manual-count").hidden = n === 0;
  $("manual-count").textContent = n;
}

async function loadManualCSV(file) {
  const text = await file.text();
  const tab = !/\.csv$/i.test(file.name) && text.split("\n", 1)[0].includes("\t");
  const rows = tab
    ? text.split(/\r?\n/).filter(Boolean).map((l) => l.split("\t"))
    : parseCSV(text).filter((r) => r.some((c) => c !== ""));
  if (!rows.length) return;
  const head = rows[0].map((h) => h.trim().toLowerCase());
  let qi = head.indexOf("query"), mi = head.indexOf("match");
  let body = rows.slice(1);
  if (qi < 0 || mi < 0) {
    // no header: the first two columns
    [qi, mi, body] = [0, 1, rows];
  }
  $("manual").tBodies[0].replaceChildren();
  for (const r of body) addManualRow(r[qi] ?? "", r[mi] ?? "");
  $("manual-box").open = true;
}

const csvField = (v) => (/[",\n\r]/.test(v) ? `"${v.replace(/"/g, '""')}"` : v);
const toCSV = (head, rows) => [head, ...rows].map((r) => r.map(csvField).join(",")).join("\n") + "\n";

// ---- R script that reproduces the results ---------------------------------

// An R string literal (JSON string syntax is valid R)
const rStr = (x) => JSON.stringify(x);
const rVec = (xs) => (xs.length ? `c(\n  ${xs.map(rStr).join(",\n  ")}\n)` : "character()");

function rScript(run) {
  const v = versionInfo;
  const install = v?.commit
    ? `remotes::install_github("joelnitta/taxastand@${v.commit}")` +
      (v.dirty ? "\n# (the page was built from this commit plus uncommitted changes, so results may differ slightly)" : "")
    : `remotes::install_github("joelnitta/taxastand")`;
  const r = run.ref;
  let load, refNote;
  if (r.file) {
    load = `ref <- ts_optimize_ref(ts_load_ref(file = ${rStr(r.file)}))`;
    refNote = `Your own file, ${r.file} (put it in the working directory)`;
  } else {
    load = `ref <- ts_optimize_ref(ts_load_ref(source = ${rStr(r.source)}, version = ${rStr(r.version)}))`;
    refNote = `${r.title}, version ${r.version}${r.note ? ` (${r.note})` : ""}; license ${r.license}`;
  }
  const opts = `max_dist = ${run.maxDist}`;
  const closest = `closest_only = ${run.closest ? "TRUE" : "FALSE"}`;
  const resolve = run.manual.length
    ? [
        "manual_match <- data.frame(",
        `  query = ${rVec(run.manual.map((m) => m.query)).replace(/\n/g, "\n  ")},`,
        `  match = ${rVec(run.manual.map((m) => m.match)).replace(/\n/g, "\n  ")}`,
        ")",
        "",
        `matches <- ts_match_names(query, ref, manual_match = manual_match, ${opts})`,
        `results <- ts_resolve_names(matches, ref, ${closest})`,
      ].join("\n")
    : `results <- ts_resolve_names(query, ref, ${opts}, ${closest})`;
  return `# Reproduce results from the taxastand online name resolver
#
# Made:       ${run.date.toISOString()}
# Page:       ${location.href.split(/[?#]/)[0]}
# taxastand:  ${v ? `${v.version}, commit ${v.commit}` : "unknown version"}
# Reference:  ${refNote}
# Options:    ${opts}, ${closest}
# The page ran ${rVersion} in the browser (webR).
#
# The page loads only the genera your names need; ts_load_ref() below loads the
# whole reference, which gives the same results but can be a large download.
# ts_optimize_ref() prepares it once, as the page does, for faster matching.
# Please cite the reference you use (see ts_show_ref_sources()).

# install.packages("remotes")
${install}
library(taxastand)

${load}

query <- ${rVec(run.queries)}

${resolve}

results
# write.csv(results, "resolved-names.csv", row.names = FALSE, na = "")
`;
}

function downloadText(text, name, type) {
  const a = document.createElement("a");
  a.href = URL.createObjectURL(new Blob([text], { type }));
  a.download = name;
  a.click();
  URL.revokeObjectURL(a.href);
}

// Minimal RFC 4180 parser (quoted fields, doubled quotes, embedded newlines).
function parseCSV(text) {
  const rows = []; let row = [], field = "", q = false;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (q) {
      if (c === '"' && text[i + 1] === '"') { field += '"'; i++; }
      else if (c === '"') q = false;
      else field += c;
    } else if (c === '"') q = true;
    else if (c === ",") { row.push(field); field = ""; }
    else if (c === "\n") { row.push(field); rows.push(row); row = []; field = ""; }
    else if (c !== "\r") field += c;
  }
  if (field || row.length) { row.push(field); rows.push(row); }
  return rows;
}

function render(text) {
  const [head, ...rows] = parseCSV(text);
  const rev = head.indexOf("needs_review"), res = head.indexOf("resolved_name");
  // name columns get room to wrap; the short ones stay on one line
  const nameCols = new Set(["query", "resolved_name", "matched_name"]);
  const cellClass = head.map((h) => (nameCols.has(h) ? "name" : "short"));
  const t = $("out");
  t.replaceChildren();
  const thead = document.createElement("thead");
  const tbody = document.createElement("tbody");
  const tr = (cells, tag, cls) => {
    const r = document.createElement("tr");
    if (cls) r.className = cls;
    cells.forEach((c, i) => {
      const d = document.createElement(tag);
      d.textContent = c;
      if (tag === "td") d.className = cellClass[i];
      if (tag === "th") d.scope = "col";
      r.append(d);
    });
    return r;
  };
  thead.append(tr(head, "th"));
  for (const r of rows) {
    tbody.append(tr(r, "td", r[res] === "" ? "nomatch" : r[rev] === "TRUE" ? "review" : ""));
  }
  t.append(thead, tbody);
  $("out-wrap").hidden = false;
  $("legend").hidden = false;
}

// "How to use" links in the resolve tab switch to that tab
document.querySelectorAll("[data-help-link]").forEach((a) =>
  a.addEventListener("click", (e) => {
    e.preventDefault();
    document.querySelector('[data-bs-target="#tab-help"]').click();
  }),
);

$("source").addEventListener("change", () => { $("ref-file-box").hidden = $("source").value !== "upload"; });
$("names-file").addEventListener("change", async (e) => {
  const f = e.target.files[0];
  if (f) $("names").value = (await f.text()).split(/\r?\n/).join("\n");
});
$("run").addEventListener("click", run);
$("download").addEventListener("click", () => downloadText(csv, "taxastand-resolved-names.csv", "text/csv"));
$("download-r").addEventListener("click", () => {
  if (lastRun) downloadText(rScript(lastRun), "taxastand-resolve-names.R", "text/plain");
});
$("manual-add").addEventListener("click", () => addManualRow());
$("manual-clear").addEventListener("click", () => { $("manual").tBodies[0].replaceChildren(); updateManualCount(); });
$("manual-file").addEventListener("change", async (e) => {
  const f = e.target.files[0];
  if (f) await loadManualCSV(f);
  e.target.value = ""; // allow loading the same file again
});
addManualRow();

init().catch((e) => status(`Could not start R: ${e.message || e}`, "danger"));
