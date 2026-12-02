# The basics

This vignette explains the three basic steps of the taxonomic name
resolution workflow, which consist of:

1.  Name parsing
2.  Name matching
3.  Name resolution

## Setup

We’ll start by loading `taxastand`. For more information on installing
`taxastand`, see
[here](https://joelnitta.github.io/taxastand/index.html#installation).

``` r

library(taxastand)
```

## Name parsing

In R, scientific names are often just stored as character vectors
(strings). For example,

``` r

example_name <- "Crepidomanes minutum (Bl.) K. Iwats."
```

However, such a name actually consists of several distinct parts:

    "Crepidomanes minutum (Bl.) K. Iwats."
    ------------- ------- ---------------
          |         |          |
        genus    specific    author
                 epithet

Furthermore, in the case of this name, it was originally named by Blume
(`(Bl.)`), then transferred to a different genus by Iwatsuki
(`K. Iwats.`).

When working with taxonomic names, it can be useful to **parse** the
name into its component parts. That is what
[`ts_parse_names()`](https://joelnitta.github.io/taxastand/reference/ts_parse_names.md)
does. It takes a character vector as input and returns a dataframe:

``` r

ts_parse_names(example_name)
#>                                   name id genus_hybrid_sign   genus_name
#> 1 Crepidomanes minutum (Bl.) K. Iwats.  1              <NA> Crepidomanes
#>   species_hybrid_sign specific_epithet infraspecific_rank infraspecific_epithet
#> 1                <NA>          minutum               <NA>                  <NA>
#>            author
#> 1 (Bl.) K. Iwats.
```

The first column, `name`, is the original input name. `id` is a unique
identifier attached to the name. The rest of the columns are [the parsed
components of the
name](https://joelnitta.github.io/taxastand/reference/ts_parse_names.html#value).

Note that the name parsing algorithm used by `taxastand` is
case-sensitive! It assumes that the [standard capitalization of
scientific
names](https://en.wikipedia.org/wiki/Binomial_nomenclature#Writing_binomial_names)
is being used: genus is capitalized, specific epithet is lower case,
author is capitalized as a proper noun, etc. **Name parsing probably
won’t work without this type of capitalization.**

Now that we’ve parsed a name, in the next section we will see why this
is useful for matching names to each other.

## Name matching

One reason that name parsing is important is because some scientific
names may differ only in certain components.

For example, the name [*Hymenophyllum
wilsonii*](https://www.tropicos.org/name/Search?name=Hymenophyllum%20wilsonii)
corresponds to two different scientific names with different authors,
*Hymenophyllum wilsonii* Fée and *Hymenophyllum wilsonii* Hook.

We can see this by querying the name without an author:

``` r

ts_match_names(
  "Hymenophyllum wilsonii",
  c(
    "Hymenophyllum wilsonii Fée",
    "Hymenophyllum wilsonii Hook."
  ),
  simple = TRUE
)
#>                    query                    reference match_type
#> 1 Hymenophyllum wilsonii   Hymenophyllum wilsonii Fée  canonical
#> 2 Hymenophyllum wilsonii Hymenophyllum wilsonii Hook.  canonical
```

[`ts_match_names()`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md)
matches both scientific names[^1], because the algorithm it can’t
distinguish between them without additional information. So **it is
almost always better to include the taxonomic author in the query**, to
distinguish between such cases.

However, there can be quite a bit of variation in how authors are
recorded. Sometimes names are abbreviated to different lengths, or the
basionym author (an author name in parentheses) might get left out by
accident, etc. The algorithm used by `taxastand` can account for this
(to a point). Here is an example where the query lacks a basionym
author:

``` r

ts_match_names(
  "Hymenophyllum taiwanense C. V. Morton",
  c(
    "Hymenophyllum taiwanense (Tagawa) C. V. Morton",
    "Hymenophyllum taiwanense De Vol"
  ),
  simple = TRUE
)
#>                                   query
#> 1 Hymenophyllum taiwanense C. V. Morton
#>                                        reference match_type
#> 1 Hymenophyllum taiwanense (Tagawa) C. V. Morton   basionym
```

The name matching algorithm was able to narrow the match down to
`Hymenophyllum taiwanense (Tagawa) C. V. Morton` even though the query
lacked `(Tagawa)`. Furthermore, the `match_type` tells us how the
matching was done: `basionym` means a match after ignoring the basionym
author, and `match_side` (`reference`) says that it was the reference
name that had it. **Results that weren’t identical** (`exact`) **should
be checked according to their type**: some, like `basionym`, are usually
safe to accept, while others, especially fuzzy matches (`fuzzy`), always
need to be verified. The table in
[`?ts_match_names`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md)
(“What to do next, by match type and side”) gives guidance for each
type. The `needs_review` column does this for you: it is `TRUE` for the
types that should be checked (and for any query with more than one
match), so `results[which(results$needs_review), ]` lists what to look
at.

Here is a summary of the values taken by `match_type` (also documented
in the “Match types” section of
[`?ts_match_names`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md),
ordered by how much each can be trusted):

- `exact`: Exact match to all parts of the name (genus hybrid marker,
  genus name, species hybrid marker, species epithet, infraspecific rank
  signifier, infraspecific rank, author string).
- `autonym` (only applies if `match_autonyms` is `TRUE`): Exact match
  after an autonym (such as `Blechnum lunare var. lunare`) is collapsed
  to the species name (`Blechnum lunare`).
- `punct`: Exact match to all parts of the name after removing
  mis-matching spaces, periods, non-ASCII author name characters, etc.
- `basionym`: Match after excluding the basionym author. For example,
  `Cardaminopsis umbrosa Czerep.`
  vs. `Cardaminopsis umbrosa (Turcz.) Czerep.`; the basionym author is
  `(Turcz.)`.
- `in_author`: Match after excluding all *in* elements. An *in* element
  refers to phrases such as `Tagawa in Morton`. The version excluding
  *in* elements is `Tagawa`.
- `ex_validating`: Match after excluding the first author of an *ex*
  citation, keeping the author after *ex*. For `Hook. ex Smith`, Smith
  validly published the name and is its author under the botanical Code,
  so `Hook. ex Smith` and `Smith` are the same name. A basionym author
  in parentheses is kept. It is also used when both names have an *ex*
  citation with the same author after *ex* but different authors before
  it (`Hook. ex Smith` and `DC. ex Smith`), or one has no author before
  it (`ex Smith`).
- `rank`: Match where all elements agree except for infraspecific rank.
- `ex_first`: Match after excluding all *in* and *ex* elements from one
  name. An *ex* element refers to phrases such as
  `Rändel ex D.F.Murray`. The version excluding *ex* elements is
  `Rändel`, the author who did *not* validly publish the name, so these
  matches are usually, but not always, the same name: check the
  reference name and author before accepting one. They are tried after
  `ex_validating`, so a reference name with the author after *ex* is
  preferred when there is one.
- `basionym_in_ex`: Match after excluding all basionym authors and all
  *in* and *ex* elements from query and reference. Like `ex_first`,
  check these matches.
- `orthvar`: Match after folding standard Latin spelling variants in the
  epithets together (`ae`/`oe` = `e`, `y` = `i`, `ph` = `f`, `rh` = `r`,
  `th` = `t`, final `ii` = `i`), e.g., `sylvestris` vs. `silvestris`.
  For queries without an author, canonical names are compared.
  Occasionally this merges epithets that are genuinely different.
- `fuzzy`: Fuzzy match for a query that has an author; match between
  whole scientific names (including the author) allowed up to the
  threshold given by `max_dist`, the [Levenshtein
  distance](https://en.wikipedia.org/wiki/Levenshtein_distance)
  including total insertions, deletions and substitutions (with
  `transpositions = TRUE`, a swap of two adjacent letters counts as one
  edit instead of two)
- `canonical`: Match by “canonical form”, i.e., genus plus specific
  epithet plus infraspecific epithet (if present), not including the
  infraspecific specifier (“subsp.”, etc.). This is used automatically
  for queries without an author; for queries with an author, it is only
  used if `match_canon` is `TRUE`.
- `fuzzy_canonical`: Fuzzy match for a query that has **no** author;
  match between “canonical forms” (see `canonical`) allowed up to the
  threshold given by `max_dist`. The author string is ignored, so it
  does not count towards the distance. All reference names within the
  threshold are returned.
- `fuzzy_genus`: Fuzzy match for a query whose genus is not in the
  reference (e.g., a misspelled genus): reference genera within
  `max_dist_genus` of the query genus are tried, and the rest of the
  name must still be within `max_dist` (the total distance includes the
  genus edits).
- `no_match`: No match detected.

For the types that ignore an element of the author (`basionym`,
`in_author`, `ex_validating`, `ex_first`, `basionym_in_ex`), the
`match_side` column says which name had it: `query`, `reference` or
`both` (`NA` for the other types). It is mostly informational, but it
tells you where to look when a match needs checking: for `ex_first`, for
example, `query` means the reference has only the author who proposed
the name, while `reference` means your query does. The “Match types”
section of
[`?ts_match_names`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md)
has a table that gives the usual confidence of each type and what to do
next.

The matching algorithm will prefer match codes higher in the list; so if
a name could be matched both by `punct` and `fuzzy`, it will be matched
based on `punct`[^2]. For queries without an author, an identical
canonical name (`canonical`) is preferred over a fuzzy canonical match
(`fuzzy_canonical`).

## Name resolution

Name resolution refers to the process of mapping a query name to its
standard version. This could just be accounting for orthographic
variations, or it could involve resolving synonyms: different names that
actually refer to the same species.

In order to conduct name resolution, we require a **taxonomic standard**
in the form of a dataframe. `taxastand` requires that the taxonomic
standard conform to [Darwin Core standards](https://dwc.tdwg.org/).
There are many sources of taxonomic data online, including
[GBIF](https://www.gbif.org/en/dataset/d7dddbf4-2cf0-4f39-9b2a-bb099caae36c),
[Catalog of Life](https://www.catalogueoflife.org/), and
[ITIS](https://www.itis.gov/) among others. The [Setting up a
reference](https://joelnitta.github.io/taxastand/articles/setup-reference.md)
vignette shows how to get a standard database such as ITIS or PPG with
[`ts_load_ref()`](https://joelnitta.github.io/taxastand/reference/ts_load_ref.md),
and how to turn your own table into the format `taxastand` needs.
`taxastand` does not check that the table is valid Darwin Core; the
[dwctaxon](https://docs.ropensci.org/dwctaxon/) package can validate it
(`dwctaxon::dct_validate()`).

`taxastand` comes supplied with an example taxonomic standard for filmy
ferns (family Hymenophyllaceae):

``` r

# Load example reference taxonomy in Darwin Core format
data(filmy_taxonomy)

# Take a look at the columns used by taxastand
head(filmy_taxonomy[c(
  "taxonID", "acceptedNameUsageID", "taxonomicStatus", "scientificName"
)])
#>    taxonID acceptedNameUsageID taxonomicStatus
#> 1 54115096                  NA   accepted name
#> 2 54133783            54115097         synonym
#> 3 54115097                  NA   accepted name
#> 4 54133784            54115098         synonym
#> 5 54115098                  NA   accepted name
#> 6 54133785            54115099         synonym
#>                              scientificName
#> 1             Cephalomanes atrovirens Presl
#> 2                Trichomanes crassum Copel.
#> 3 Cephalomanes crassum (Copel.) M. G. Price
#> 4           Trichomanes densinervium Copel.
#> 5 Cephalomanes densinervium (Copel.) Copel.
#> 6         Trichomanes infundibulare Alderw.
```

Here, `taxonID` is a unique identifier for each taxonomic name.
`acceptedNameUsageID` only applies in the case of synonyms: it tells us
the `taxonID` of the accepted name corresponding to that synonym.
`taxonomicStatus` describes the status of the name, typically either as
an accepted name, synonym, or something else (“dubious”, etc.). Finally,
the `scientificName` is the full scientific name, preferably with the
author.

In its most simple usage,
[`ts_resolve_names()`](https://joelnitta.github.io/taxastand/reference/ts_resolve_names.md)
can take as input a character vector to `query`, and provide the
resolved name in the taxonomic standard (`reference`):

``` r

ts_resolve_names("Gonocormus minutum", filmy_taxonomy)
#>                query                        resolved_name
#> 1 Gonocormus minutum Crepidomanes minutum (Bl.) K. Iwats.
#>                     matched_name resolved_status matched_status      match_type
#> 1 Gonocormus minutus (Bl.) Bosch   accepted name        synonym fuzzy_canonical
#>   dist match_side needs_review
#> 1    1       <NA>         TRUE
```

In this case, the query, `Gonocormus minutum` was a misspelled name that
is actually a synonym for *Crepidomanes minutum* (Bl.) K. Iwats. Under
the hood,
[`ts_resolve_names()`](https://joelnitta.github.io/taxastand/reference/ts_resolve_names.md)
is calling both
[`ts_parse_names()`](https://joelnitta.github.io/taxastand/reference/ts_parse_names.md)
and
[`ts_match_names()`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md)
to do parsing and matching steps before name resolution[^3].

However, when used this way,
[`ts_resolve_names()`](https://joelnitta.github.io/taxastand/reference/ts_resolve_names.md)
may not be able to provide a resolved name if the input is not matched
unambiguously:

``` r

alatum_res <- ts_resolve_names("Didymoglossum alatum", filmy_taxonomy)
alatum_res
#>                  query resolved_name                         matched_name
#> 1 Didymoglossum alatum          <NA>     Didymoglossum alatum (Sw.) Desv.
#> 2 Didymoglossum alatum          <NA> Didymoglossum alatum (Schkuhr) Presl
#>   resolved_status    matched_status match_type dist match_side needs_review
#> 1            <NA> ambiguous synonym  canonical   NA       <NA>         TRUE
#> 2            <NA> ambiguous synonym  canonical   NA       <NA>         TRUE
```

In this case, name resolution using the default settings produced 2
possible answers, but no `resolved_name`. The trouble is that our query
lacked an author. A query without an author is matched on its canonical
name (genus, specific epithet, and infraspecific epithet), ignoring the
author (match type `canonical`, or `fuzzy_canonical` if the name also
needs fuzzy matching). Here the reference contains two different names
with the same canonical name, *Didymoglossum alatum* (Sw.) Desv. and
*Didymoglossum alatum* (Schkuhr) Presl, and they resolve to different
accepted names, so there is no way to tell which one was meant. The
remedy is to include the author in the query:

``` r

ts_resolve_names("Didymoglossum alatum (Sw.) Desv.", filmy_taxonomy)
#>                              query                       resolved_name
#> 1 Didymoglossum alatum (Sw.) Desv. Vandenboschia radicans (Sw.) Copel.
#>                       matched_name resolved_status    matched_status match_type
#> 1 Didymoglossum alatum (Sw.) Desv.   accepted name ambiguous synonym      exact
#>   dist match_side needs_review
#> 1   NA       <NA>        FALSE
```

With the author, the query matches a single name exactly (`exact`),
which resolves to its accepted name.

Name resolution workflows typically involve tweaking the matching
arguments (such as `match_canon` and `max_dist`) to resolve as many
names as possible automatically, followed by some amount of manual
editing of the names that remain unresolved.

A benefit of `taxastand` is that, if during the name resolution workflow
we discover mistakes in the reference database, the reference database
can be edited so that the query names resolve correctly (this is not
possible with packages that rely on querying a remote taxonomic database
that can’t be modified by the user). The
[dwctaxon](https://docs.ropensci.org/dwctaxon/) package has functions
for editing Darwin Core taxonomic data, such as adding and modifying
rows while keeping synonyms mapped correctly.

## Large references

If you will match several batches of queries against a large reference,
optimize it once with
[`ts_optimize_ref()`](https://joelnitta.github.io/taxastand/reference/ts_optimize_ref.md);
see [Large
references](https://joelnitta.github.io/taxastand/articles/setup-reference.html#large-references)
in the “Setting up a reference” vignette.

[^1]: Note that
    [`ts_match_names()`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md)
    did the name parsing by calling
    [`ts_parse_names()`](https://joelnitta.github.io/taxastand/reference/ts_parse_names.md)
    for us internally. This is usually fine, but it can also take parsed
    names (dataframes) produced by
    [`ts_parse_names()`](https://joelnitta.github.io/taxastand/reference/ts_parse_names.md)
    as input to either `query` or `reference.`

[^2]: The algorithm used by `taxastand` is optimized for plants, algae,
    and fungi, which vary in their [taxonomic
    rules](https://www.iaptglobal.org/icn) somewhat from animals. For
    example, plants include basionym authors in parentheses followed by
    the combination author, and typically don’t include the year,
    whereas animals normally include the year and may not provide the
    combination author.

[^3]: You can use the output of
    [`ts_match_names()`](https://joelnitta.github.io/taxastand/reference/ts_match_names.md)
    to the `query` input of
    [`ts_parse_names()`](https://joelnitta.github.io/taxastand/reference/ts_parse_names.md)
    if you want to see the matching results first.
