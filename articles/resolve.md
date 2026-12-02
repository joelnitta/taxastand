# Resolve names online

Match species names to a reference taxonomy and resolve synonyms to
accepted names with
[`ts_resolve_names()`](https://joelnitta.github.io/taxastand/reference/ts_resolve_names.md).
It runs **entirely in your browser** (via
[webR](https://docs.r-wasm.org/webr/latest/)); your names are never sent
to a server. The first visit downloads the R runtime (tens of MB).

- Resolve
- How to use

Starting R…

## 1. Reference

ppg – Pteridophyte Phylogeny Group (latest release; CC BY 4.0) Upload my
own (Darwin Core CSV/TSV)

Reference file (Darwin Core CSV or tab-separated)

Only the genera in your list (and similar genera, for misspellings) are
downloaded. See [How to use](#) for the sources and file format.

## 2. Names

Or load names from a text file (one name per line):

Max. distance

Closest fuzzy matches only

Manual matches (optional) click to set your own matches

Match a name yourself: it is matched to the reference name you give,
instead of the automatic match (match type `manual`). The reference name
must be written exactly as in the reference, author included, as in the
`matched_name` column. Load a CSV with columns `query` and `match`, or
type the pairs below.

| Your name (`query`) | Reference name (`match`) |     |
|---------------------|--------------------------|-----|

Add row

Load CSV

Clear

Resolve

Download CSV

Download R script

yellow needs review   red not resolved

## Steps

1.  **Choose a reference.** Your names are matched to the names in this
    taxonomy.
2.  **Enter your names**, one per line, or load a text file with one
    name per line. Authors are optional, but they help: with an author,
    a name can be matched exactly and homonyms can be told apart. Use
    standard capitalization, because the parts of a name are recognized
    by it: genus with a capital first letter, epithets in lower case,
    and authors as usually written (e.g. `Asplenium nidus L.`, not
    `asplenium nidus l.` or `ASPLENIUM NIDUS`). Names that cannot be
    parsed are left out of the results.
3.  **Click Resolve.** Each name is matched to the reference, then
    synonyms are resolved to their accepted names.
4.  **Check the rows marked for review** (yellow) and the unresolved
    ones (red). If a name was matched wrongly or not at all, add a
    **manual match** for it and resolve again.
5.  **Download the results** as CSV, and the **R script** that
    reproduces them.

## Manual matches

A manual match tells the resolver which reference name one of your names
is (`manual_match` in
[`ts_match_names()`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md)).
It replaces the automatic match, and the row gets match type `manual`;
synonyms are then resolved as usual. Give the reference name exactly as
the reference has it, author included; copying it from the
`matched_name` column is the easiest way. A reference name that is not
in the reference stops the run with an error.

On the **Resolve** tab, click **Manual matches (optional)**, below the
options, to open it. Each row is one pair: type your name in the left
box and the reference name in the right box, and click **Add row** for
another pair. Or click **Load CSV** to fill the rows from a CSV file
with the columns `query` (your name) and `match` (the reference name);
keep the file to use the same matches again.

## Reproducing the results in R

**Download R script** (after a run) gives an R script that repeats the
run with the [taxastand](https://github.com/joelnitta/taxastand)
package: it installs the exact version of taxastand the page uses, loads
the same version of the reference, and resolves your names with the same
options and manual matches. Its header records the date, the versions
and the reference's license. Keep it with your results, for example as
part of the methods of a study. If you used your own reference file, put
that file next to the script.

## Reference taxonomies

These are the sources of
[`ts_load_ref()`](https://joelnitta.github.io/taxastand/reference/ts_load_ref.md).
Each has its own license, shown in the menu; please cite the source you
use.

- **ppg**: the Pteridophyte Phylogeny Group classification of ferns and
  lycophytes, latest release, from GitHub.
- **wfo**: World Flora Online Plant List (vascular plants and
  bryophytes).
- **col, gbif, itis, ncbi, ott, fb, slb**: Catalogue of Life, GBIF
  Backbone, ITIS, NCBI Taxonomy, Open Tree Taxonomy, FishBase and
  SeaLifeBase, from the [taxadb](https://docs.ropensci.org/taxadb/)
  snapshots (cite taxadb as well: Norman, Chamberlain & Boettiger 2020,
  [doi:10.1111/2041-210X.13440](https://doi.org/10.1111/2041-210X.13440)).

WFO and the taxadb sources are large, so the page downloads only the
genera in your list, plus genera within two letters of a genus the
source does not have (for misspelled genera). These come from
genus-sorted copies of the sources at
[huggingface.co/datasets/joelnitta/taxastand-refs](https://huggingface.co/datasets/joelnitta/taxastand-refs);
the results are the same as with the full source.

**Your own reference**: a CSV or tab-separated file in [Darwin
Core](https://dwc.tdwg.org/terms/#taxon) format, with at least these
columns:

- taxonID: A unique ID for each name.

- scientificName: The name, with its author if known.

- taxonomicStatus:

  For example `accepted` or `synonym`.

- acceptedNameUsageID:

  For a synonym, the `taxonID` of its accepted name.

## Options

- Max. distance:

  The largest number of spelling differences (letters inserted, deleted
  or substituted) allowed for a fuzzy match; `max_dist` in R. Default 3.
  Use 0 to turn off fuzzy matching. A misspelled genus can differ by up
  to two letters from the reference genus, and those letters count
  towards this total.

- Closest fuzzy matches only:

  When a name has several fuzzy matches, keep only those at the smallest
  distance (ties are all kept) and drop the more distant ones, which are
  often unrelated names; `closest_only` in R.

## Result columns

A name can have more than one row, when it matched several names in the
reference.

- query: Your name.

- resolved_name: The accepted name, after resolving synonyms. Empty if
  the name was not matched, or if its matches lead to more than one
  accepted name.

- matched_name: The reference name your name was matched to.

- resolved_status:

  The taxonomic status of the resolved name in the reference (normally
  `accepted`).

- matched_status:

  The taxonomic status of the matched name, for example `accepted` or
  `synonym`.

- match_type: How the name was matched (see below).

- dist: For fuzzy matches, the number of spelling differences between
  your name and the matched name.

- match_side:

  For matches that ignore part of the author citation, which name had
  that part: `query` (yours), `reference` or `both`.

- needs_review:

  `TRUE` if you should check the row: the match type is less certain
  (see below), the name matched more than one reference name, or it was
  not matched or resolved.

## Match types

Types are tried in this order, and the first that finds a match is
reported, so earlier types are more certain. Full details are in
[`ts_match_names()`](https://joelnitta.github.io/taxastand/reference/ts_match_names.html#match-types).

| match_type | Meaning | Review? |
|----|----|----|
| `exact` | Identical, author included. | No |
| `punct` | Identical apart from spaces, periods, capitals and accents. | No |
| `basionym` | Identical once the basionym author in parentheses, e.g. `(Turcz.)`, is dropped. | No |
| `in_author` | Identical once an *in* citation is dropped (`Tagawa in Morton` → `Tagawa`). | No |
| `ex_validating` | Identical once the author before *ex* is dropped; the same name under the Code. | No |
| `rank` | Identical apart from the infraspecific rank (`var.` vs. `subsp.`). | No |
| `ex_first` | Matched on the author *before* *ex*; usually, but not always, the same name. | Yes |
| `basionym_in_ex` | Identical once basionym authors and *in*/*ex* citations are dropped from both names. | Yes |
| `canonical` | Genus and epithets identical; the author was ignored (always the case for names without an author). Homonyms can give several matches. | Yes |
| `orthvar` | Identical once Latin spelling variants are folded (`sylvestris` = `silvestris`). | Yes |
| `fuzzy`, `fuzzy_canonical` | Within the max. distance of a reference name (with or without the author): a misspelling is assumed. | Yes, always |
| `fuzzy_genus` | The genus is not in the reference but is close to one that is, and the rest of the name then matches. | Yes, always |
| `no_match` | Nothing in the reference was close enough. | Yes |

## Limits

- Names are parsed as genus + epithet(s) + author. Names that cannot be
  parsed, such as a genus alone or a lower-case genus, are left out of
  the results.
- Everything runs in your browser, so very long lists are slow; for
  large jobs, use the
  [taxastand](https://github.com/joelnitta/taxastand) R package.
