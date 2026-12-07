# Load a reference from a named source, a URL or a file

Gets a table of taxonomic names in Darwin Core format, by downloading it
(from a named source or a URL) or reading it from a local file,
optionally keeps only some taxa, and formats it with
[`ts_format_ref()`](https://joelnitta.github.io/taxastand/reference/ts_format_ref.md).
The result can be used directly as `ref` in
[`ts_match_names()`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md)
and
[`ts_resolve_names()`](https://joelnitta.github.io/taxastand/reference/ts_resolve_names.md),
or passed to
[`ts_optimize_ref()`](https://joelnitta.github.io/taxastand/reference/ts_optimize_ref.md).

## Usage

``` r
ts_load_ref(
  source = NULL,
  url = NULL,
  file = NULL,
  version = NULL,
  cache_dir = NULL,
  taxon = NULL,
  rank = NULL,
  col_map = NULL,
  drop_ranks = ts_ranks_above_species(),
  keep_cols = NULL,
  refresh = FALSE,
  strip_year = TRUE
)
```

## Arguments

- source:

  Character; name of a source to download (see Details and
  [`ts_show_ref_sources()`](https://joelnitta.github.io/taxastand/reference/ts_show_ref_sources.md)).

- url:

  Character; HTTPS URL of a file. It must be a direct link to the file
  itself, not to a web page about it. Links that redirect to the file
  are fine.

- file:

  Character; path to a file.

- version:

  Optional character. For `source`, the version to download, such as
  `"2026-06"` for `"wfo"` (versions from `"2022-12"` on) or `"v2.1.0"`
  for `"ppg"`; the default is the latest version (see
  `ts_show_ref_sources(versions = TRUE)` for the versions you can use).
  For `url` and `file`, a label for the version of the data, which is
  only stored in the `ts_source` attribute of the result so the
  reference can be cited.

- cache_dir:

  Character; folder in which to keep downloaded files. Default `NULL`
  (see Details).

- taxon, rank:

  Optional; keep only these taxa (and their synonyms), as in
  [`ts_subset_ref()`](https://joelnitta.github.io/taxastand/reference/ts_subset_ref.md).

- col_map, drop_ranks:

  Passed to
  [`ts_subset_ref()`](https://joelnitta.github.io/taxastand/reference/ts_subset_ref.md)
  (`col_map`) and
  [`ts_format_ref()`](https://joelnitta.github.io/taxastand/reference/ts_format_ref.md)
  (both). Not needed for named sources.

- keep_cols:

  Passed to
  [`ts_format_ref()`](https://joelnitta.github.io/taxastand/reference/ts_format_ref.md):
  names of other columns to keep, such as `"nomenclaturalStatus"`. For
  named sources that only read some columns of the file (such as
  `"wfo"`), these are read too.

- refresh:

  Logical; download again even if the file is already in `cache_dir`?
  Default `FALSE`.

- strip_year:

  Passed to
  [`ts_format_ref()`](https://joelnitta.github.io/taxastand/reference/ts_format_ref.md):
  remove a year at the end of a name or author (as in NCBI's
  `"C.Presl, 1836"`)? Default `TRUE`.

## Value

A dataframe as returned by
[`ts_format_ref()`](https://joelnitta.github.io/taxastand/reference/ts_format_ref.md),
with the `ts_source` attribute describing where the data came from (the
source, URL or file, version, license and citation if known, and the
date it was read).

## Details

Give the data in one of three ways, and only one:

- `source`: the name of a source that taxastand knows how to download,
  such as `"wfo"` (World Flora Online) or `"itis"` (the Integrated
  Taxonomic Information System). See
  [`ts_show_ref_sources()`](https://joelnitta.github.io/taxastand/reference/ts_show_ref_sources.md)
  for the list, licenses and how to cite them. The latest version is
  used unless you give a `version`, and the version that was used is
  recorded in the result.

- `url`: a direct link (HTTPS) to a file, not to a web page about it.

- `file`: the path to a file on your computer.

A file can be a comma- or tab-separated text file (such as `.csv`,
`.tsv` or `.txt`, also compressed as `.gz`), a zipped Darwin Core
Archive (`.zip`), or a Parquet file (which needs the nanoparquet or the
duckdb package; `"itis"`, `"col"`, `"gbif"`, `"ncbi"`, `"ott"`, `"fb"`
and `"slb"` are Parquet files of the
[taxadb](https://docs.ropensci.org/taxadb/) snapshots). Those seven
sources are downloaded from data.source.coop, a site that taxastand does
not control; if it is down, `"wfo"`, `"ppg"`, `url` and `file` still
work (a Parquet file can be downloaded by hand and given as `file`). The
NCBI Taxonomy (`"ncbi"`) is filtered: only scientific names and their
synonyms are kept, and common names, acronyms, BLAST names, type
material and the "authority" entries (which repeat a name with its
author) are removed. For unfiltered NCBI data, obtain it yourself and
give it as `file` (or `url`), which are not filtered. The type is found
from the contents of the file, not its name. For a Darwin Core Archive,
the file with the taxa (the "core") and its columns are found from the
`meta.xml` file in the archive. All columns are read as text.

Steps:

1.  The file is downloaded (for `source` and `url`). It is saved to a
    temporary file first and moved into place only when complete, so an
    interrupted download leaves nothing behind.

2.  The file is read.

3.  If `taxon` is given,
    [`ts_subset_ref()`](https://joelnitta.github.io/taxastand/reference/ts_subset_ref.md)
    keeps only those taxa and their synonyms.

4.  The table is formatted with
    [`ts_format_ref()`](https://joelnitta.github.io/taxastand/reference/ts_format_ref.md).

Nothing is downloaded or written unless this function is called.
Downloads are kept in a folder for reuse: `cache_dir` if given,
otherwise the folder in the option `taxastand.cache_dir` if set,
otherwise a folder in
[`tempdir()`](https://rdrr.io/r/base/tempfile.html), which is removed
when R closes. To keep downloads between R sessions, give a `cache_dir`
(or set the option). If the file is already there, it is used and not
downloaded again, unless `refresh = TRUE`.

A named `source` also works without the internet once it is in the
cache. A download is recorded in a small index file in the cache folder,
so a `version` that was downloaded before is loaded without any request.
With no `version` (the latest), the internet is asked first so that new
versions are found; if it cannot be reached, the newest cached version
is used, and a message says which. A `source` that is not in the cache
needs the internet, and so does `refresh = TRUE`. See
[`ts_show_ref_cache()`](https://joelnitta.github.io/taxastand/reference/ts_show_ref_cache.md)
and
[`ts_clear_ref_cache()`](https://joelnitta.github.io/taxastand/reference/ts_show_ref_cache.md)
to check and free the space. To silence the messages, set
`options(taxastand.verbosity = "quiet")` (see
[`taxastand-package`](https://joelnitta.github.io/taxastand/reference/taxastand-package.md)).
Downloads from named sources can be large (World Flora Online is about
120 MB, and GBIF about 360 MB), so loading can take a few minutes. Large
tables also need a lot of memory (a few GB for GBIF). For Parquet files,
if the duckdb package is installed and `taxon` is given, only the rows
for `taxon` and their synonyms are read, which is much faster and needs
much less memory; the result is the same.

Checking that the data are what you expect is up to you: the
[dwctaxon](https://docs.ropensci.org/dwctaxon/) package can validate
Darwin Core taxonomic data. Check the license of the data before reusing
it.

## Examples

``` r
# Read a reference from a file, with no download
f <- tempfile(fileext = ".csv")
write.csv(
  data.frame(
    taxonID = c("1", "2"), acceptedNameUsageID = c("1", "1"),
    taxonomicStatus = c("accepted", "synonym"),
    scientificName = c(
      "Polypodium vulgare L.", "Polypodium rotundatum Willd."
    )
  ),
  f,
  row.names = FALSE
)
ts_load_ref(file = f, version = "example")
#> Loaded 2 names from /tmp/RtmpBTSBte/file1b971a7fe2c7.csv (version example).
#>   taxonID acceptedNameUsageID taxonomicStatus               scientificName
#> 1       1                   1        accepted        Polypodium vulgare L.
#> 2       2                   1         synonym Polypodium rotundatum Willd.

if (FALSE) { # interactive()
# Download a named source, which needs internet, and keep only one family.
# The file goes to a temporary folder unless you give `cache_dir`, where it
# is kept so it is not downloaded again next time.
ref <- ts_load_ref(source = "wfo", taxon = "Polypodiaceae")

# A direct HTTPS link to a file works too, with the `url` argument
ref <- ts_load_ref(
  url = paste0(
    "https://raw.githubusercontent.com/pteridogroup/ppg/v2.1.0/",
    "data/ppg.csv"
  ),
  taxon = "Polypodiaceae"
)
}
```
