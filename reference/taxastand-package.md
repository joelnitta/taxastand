# taxastand: Taxonomic Name Standardization

Standardizes taxonomic names by matching species names to entries in a
reference taxonomy, either downloaded from a named source (such as World
Flora Online or the Pteridophyte Phylogeny Group classification) or
supplied by the user, then resolving synonyms to their accepted names.
Fuzzy matching on parsed name components (genus, epithet, author,
infraspecific rank, etc.) allows for orthographic differences between
the query and reference names. This facilitates reproducible joining of
datasets that use different taxonomic synonyms for the same species.

## Messages

Functions give messages (and some warnings, such as for names that could
not be parsed) to tell you what happened. To turn them off for a whole
session, set the option `taxastand.verbosity`:

    options(taxastand.verbosity = "quiet")

The default is `"inform"`. Errors and warnings about problems with your
input (for example, a `taxon` that was not found) are always given. To
silence a single call, use
[`suppressMessages()`](https://rdrr.io/r/base/message.html) or
[`suppressWarnings()`](https://rdrr.io/r/base/warning.html), or
[`withr::with_options()`](https://withr.r-lib.org/reference/with_options.html).

## See also

Useful links:

- <https://joelnitta.github.io/taxastand/>

- <https://github.com/joelnitta/taxastand>

- Report bugs at <https://github.com/joelnitta/taxastand/issues>

## Author

**Maintainer**: Joel Nitta <joelnitta@gmail.com>
([ORCID](https://orcid.org/0000-0003-4719-7472)) \[copyright holder\]

Authors:

- Joel Nitta <joelnitta@gmail.com>
  ([ORCID](https://orcid.org/0000-0003-4719-7472)) \[copyright holder\]

Other contributors:

- Cam Webb (Author of taxon-tools, from which the name parsing and
  matching code was ported) \[copyright holder\]
