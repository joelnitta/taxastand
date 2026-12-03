// Read just the genera a query needs from the genus-sorted taxadb shards on
// Hugging Face (built by https://github.com/joelnitta/taxastand-refs).
//
// Each <provider>/<L>.parquet holds the names whose genus starts with L, sorted by
// `shard_genus` in small row groups, so hyparquet can skip to the row groups for
// the wanted genera with HTTP range requests.
import {
  asyncBufferFromUrl,
  cachedAsyncBuffer,
  parquetMetadataAsync,
  parquetReadObjects,
  parquetSchema,
} from "https://cdn.jsdelivr.net/npm/hyparquet@1.33.2/+esm";

export const SHARD_BASE =
  "https://huggingface.co/datasets/joelnitta/taxastand-refs/resolve/main/";

// Fuzzy genus matching (taxastand's max_dist_genus) looks this far
const GENUS_DIST = 2;

const COLS = [
  "taxonID", "scientificName", "scientificNameAuthorship", "taxonRank",
  "taxonomicStatus", "acceptedNameUsageID",
];

export async function loadManifest() {
  const res = await fetch(SHARD_BASE + "manifest.json");
  if (!res.ok) throw new Error(`Could not get the list of sources (HTTP ${res.status})`);
  return res.json();
}

// Same rule as build-shards.R: first word of the name (after a leading hybrid
// sign), without non-letters at either end (hybrid signs, quotes)
export function genusKey(name) {
  const w = name.trim().replace(/^(×\s*|x\s+)/, "").split(/\s+/)[0] || "";
  return w.replace(/^[^\p{L}]+|[^\p{L}]+$/gu, "");
}

// Close to taxastand's .ts_depunct() for a single word: drop diacritics, keep
// only letters, digits, & and ×, lower-case. taxastand compares genera this way.
export function normGenus(g) {
  return g
    .normalize("NFD").replace(/\p{M}/gu, "")
    .replace(/æ/g, "ae").replace(/Æ/g, "AE").replace(/œ/g, "oe").replace(/Œ/g, "OE").replace(/ß/g, "ss")
    .replace(/[^A-Za-z0-9&×]/g, "")
    .toLowerCase();
}

const letterOf = (g) => (/^[A-Z]$/.test(g[0]?.toUpperCase() ?? "") ? g[0].toUpperCase() : "_");

function editDistance(a, b, max) {
  if (Math.abs(a.length - b.length) > max) return max + 1;
  let prev = Array.from({ length: b.length + 1 }, (_, j) => j);
  for (let i = 1; i <= a.length; i++) {
    const cur = [i];
    let best = i;
    for (let j = 1; j <= b.length; j++) {
      cur[j] = Math.min(prev[j] + 1, cur[j - 1] + 1, prev[j - 1] + (a[i - 1] === b[j - 1] ? 0 : 1));
      if (cur[j] < best) best = cur[j];
    }
    if (best > max) return max + 1;
    prev = cur;
  }
  return prev[b.length];
}

const indexCache = new Map(); // provider -> Map(normalized genus -> [genera])
const fileCache = new Map(); // "<provider>/<L>" -> AsyncBuffer

// All genera of a source, keyed by normalized form (one gzipped file, fetched
// once per source)
async function generaIndex(provider) {
  if (!indexCache.has(provider)) {
    const res = await fetch(`${SHARD_BASE}${provider}/genera.txt.gz`);
    if (!res.ok) throw new Error(`Could not get the genus list for ${provider} (HTTP ${res.status})`);
    const text = await new Response(res.body.pipeThrough(new DecompressionStream("gzip"))).text();
    const idx = new Map();
    for (const g of text.split("\n")) {
      if (!g) continue;
      const k = normGenus(g);
      if (!idx.has(k)) idx.set(k, []);
      idx.get(k).push(g);
    }
    indexCache.set(provider, idx);
  }
  return indexCache.get(provider);
}

async function shardFile(provider, letter) {
  const key = `${provider}/${letter}`;
  if (!fileCache.has(key)) {
    const file = await asyncBufferFromUrl({ url: `${SHARD_BASE}${key}.parquet` });
    fileCache.set(key, cachedAsyncBuffer(file));
  }
  return fileCache.get(key);
}

// The genera to fetch for a set of names, grouped by shard file letter. As in
// taxastand (.ts_genus_keep_keys()): each query genus that the source has, and
// for one it lacks, every source genus within GENUS_DIST of it (so a misspelled
// genus can still be matched, whatever its first letter).
export async function generaForNames(provider, names, letters) {
  const idx = await generaIndex(provider);
  const keep = new Set();
  const missing = new Set();
  for (const n of names) {
    const k = normGenus(genusKey(n));
    if (!k) continue;
    if (idx.has(k)) idx.get(k).forEach((g) => keep.add(g));
    else missing.add(k);
  }
  if (missing.size) {
    for (const [k, gs] of idx) {
      for (const m of missing) {
        if (editDistance(m, k, GENUS_DIST) <= GENUS_DIST) {
          gs.forEach((g) => keep.add(g));
          break;
        }
      }
    }
  }
  const wanted = new Map();
  for (const g of keep) {
    const l = letterOf(g);
    if (!letters.includes(l)) continue;
    if (!wanted.has(l)) wanted.set(l, []);
    wanted.get(l).push(g);
  }
  return wanted;
}

const csvField = (v) => {
  if (v === null || v === undefined) return "";
  const s = String(v);
  return /[",\n\r]/.test(s) ? `"${s.replace(/"/g, '""')}"` : s;
};

// Fetch the rows for `names` from `provider` and return them as CSV text (with
// counts), ready for ts_load_ref(file = ).
export async function shardCSV(provider, names, letters, onProgress = () => {}) {
  onProgress(`Finding genera in ${provider}…`);
  const wanted = await generaForNames(provider, names, letters);
  if (wanted.size === 0) return { csv: "", rows: 0, genera: 0 };
  let done = 0;
  // read the letter files in parallel
  const parts = await Promise.all([...wanted].map(async ([l, genera]) => {
    const file = await shardFile(provider, l);
    const metadata = await parquetMetadataAsync(file);
    // not every source has every column (OTT and NCBI have no authorship)
    const have = new Set(parquetSchema(metadata).children.map((c) => c.element.name));
    const cols = COLS.filter((c) => have.has(c));
    const rows = await parquetReadObjects({
      file,
      metadata,
      columns: [...cols, "shard_genus"],
      filter: { shard_genus: { $in: genera } },
    });
    onProgress(`Reading ${provider}… (${++done}/${wanted.size} files)`);
    return { cols, rows };
  }));
  const cols = parts[0].cols;
  const seen = new Set();
  const lines = [cols.join(",")];
  let n = 0;
  for (const r of parts.flatMap((p) => p.rows)) {
    const line = cols.map((c) => csvField(r[c])).join(",");
    // a row can be stored under several genera; keep one copy (rows without a
    // taxonID are never stored twice, and identical ones must all be kept)
    if (r.taxonID != null) {
      if (seen.has(line)) continue;
      seen.add(line);
    }
    lines.push(line);
    n++;
  }
  return { csv: lines.join("\n") + "\n", rows: n, genera: [...wanted.values()].flat().length };
}
