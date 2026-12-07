#' Format a taxonomic table as a reference for taxastand
#'
#' Turns a table of taxonomic names in (or close to) Darwin Core format, for
#' example from a downloaded taxonomic database, into a reference that can be
#' used by \code{\link{ts_match_names}()}, \code{\link{ts_resolve_names}()} and
#' \code{\link{ts_optimize_ref}()}.
#'
#' `ts_format_ref()` does these steps:
#'
#' 1. Renames columns according to `col_map`.
#' 2. Adds the author to the species name, if not already included. Matching
#'    uses the author, so it must be part of `scientificName`. Many databases
#'    keep the author in a separate column, `scientificNameAuthorship`; if so,
#'    these are combined.
#' 3. Drops rows whose `taxonRank` is above species, such as genus or family
#'    (see `drop_ranks`).
#' 4. Keeps the required columns, `taxonRank` and the columns that give the
#'    hierarchy (higher ranks such as `family`, and `parentNameUsageID`), and
#'    drops the rest, except for any columns named in `keep_cols`. This lets
#'    \code{\link{ts_subset_ref}()} be used after
#'    `ts_format_ref()` for most tables (see its documentation for the
#'    exception).
#' 5. Tidies values: `taxonomicStatus` is lower-cased and trimmed, empty
#'    strings become `NA`, and rows with no name and exact duplicate rows are
#'    removed. A missing `taxonID` (some databases give none to synonyms) is
#'    replaced by a made-up unique one built from the accepted name's ID and
#'    the name, such as `"taxastand:17:Foogenus_barspecies_Willd."`, because
#'    \code{\link{ts_resolve_names}()} needs every name to have an ID. It does
#'    not depend on the row, so a name gets the same ID in any subset of the
#'    table.
#'
#' There is no controlled vocabulary for taxonomic ranks, and databases differ
#' in how many infraspecific ranks they use. Rows are therefore dropped using a
#' list of ranks above species, not kept using a list of ranks to accept: a row
#' with any other rank (including an unknown rank or none) is kept.
#'
#' `ts_format_ref()` does not check that the table is valid Darwin Core
#' taxonomic data (for example, that every `acceptedNameUsageID` points to an
#' existing `taxonID`). The
#' [dwctaxon](https://docs.ropensci.org/dwctaxon/) package can validate and
#' edit such tables (see `dwctaxon::dct_validate()`).
#'
#' @param ref Dataframe of taxonomic names. Needs columns for `taxonID`,
#'   `acceptedNameUsageID`, `taxonomicStatus` and `scientificName` (see
#'   \code{\link{ts_resolve_names}()} for what they mean), either with those
#'   names or mapped to them with `col_map`. May also have
#'   `scientificNameAuthorship` and `taxonRank`.
#' @param col_map Named character vector to rename columns of `ref`. Each name
#'   is the Darwin Core name and each value is the column of `ref` that holds
#'   it.
#'   For example,
#'   `c(taxonID = "taxon_id", scientificName = "canonical_name")`.
#'   Columns that already have Darwin Core names need not be listed. Default
#'   `NULL`.
#' @param drop_ranks Character vector; rows with a `taxonRank` in this list
#'   (ignoring case) are dropped. The default is the ranks above species rank
#'   (kingdom to genus, and the ranks between them such as subfamily, tribe,
#'   section and series). Use `NULL` to keep all rows. Ignored if `ref`
#'   has no `taxonRank` column.
#' @param keep_cols Optional character vector of the names of other columns of
#'   `ref` to keep, such as `"nomenclaturalStatus"`. They are kept as they are
#'   (after `col_map` has been applied), and must all be in `ref`. Default
#'   `NULL`: only the columns listed above are kept.
#' @param source Optional list describing where the data came from, for
#'   example `list(provider = "ITIS", version = "2026", license = "CC0")`.
#'   It is stored in the `ts_source` attribute of the result.
#' @param strip_year Logical; remove a year at the end of a name or author, as
#'   in `"C.Presl, 1836"` (a comma, four digits and an optional letter)?
#'   Some sources, such as the NCBI Taxonomy, write the year, but names are
#'   usually written without it, so it would stop them from matching. Default
#'   `TRUE`. Use `FALSE` to keep the year (for example, for zoological names
#'   that are cited with it). Queries are not changed, so with `FALSE` a
#'   reference name with a year only matches a query that has the same year.
#'
#' @return A dataframe with columns `taxonID`, `acceptedNameUsageID`,
#'   `taxonomicStatus` and `scientificName` (and `taxonRank`, if `ref` had it),
#'   plus any columns for the hierarchy of the names that `ref` had: higher
#'   ranks such as `family` and `parentNameUsageID`, and any columns named in
#'   `keep_cols`. Other columns are dropped. It has the `ts_source` attribute if
#'   `source` was given.
#' @export
#' @examples
#' # A table with its own column names, and the author in a separate column
#' x <- data.frame(
#'   id = c("1", "2", "3"),
#'   accepted_id = c("1", "1", "3"),
#'   status = c("Accepted", "Synonym", "Accepted"),
#'   name = c("Polypodium vulgare", "Polypodium rotundatum", "Polypodium"),
#'   author = c("L.", "Willd.", "L."),
#'   rank = c("species", "species", "genus")
#' )
#' ts_format_ref(
#'   x,
#'   col_map = c(
#'     taxonID = "id", acceptedNameUsageID = "accepted_id",
#'     taxonomicStatus = "status", scientificName = "name",
#'     scientificNameAuthorship = "author", taxonRank = "rank"
#'   ),
#'   source = list(provider = "Example", version = "1")
#' )
ts_format_ref <- function(
  ref, col_map = NULL,
  drop_ranks = ts_ranks_above_species(),
  keep_cols = NULL,
  source = NULL,
  strip_year = TRUE
) {
  assertthat::assert_that(
    inherits(ref, "data.frame"),
    is.null(drop_ranks) || is.character(drop_ranks),
    is.null(keep_cols) || (is.character(keep_cols) && !anyNA(keep_cols)),
    is.null(source) || is.list(source),
    assertthat::is.flag(strip_year), assertthat::noNA(strip_year)
  )

  ref <- as.data.frame(ref, stringsAsFactors = FALSE)

  ref <- .ts_apply_col_map(ref, col_map)

  required <- c(
    "taxonID", "acceptedNameUsageID", "taxonomicStatus", "scientificName"
  )
  missing_req <- setdiff(required, colnames(ref))
  assertthat::assert_that(
    length(missing_req) == 0,
    msg = paste0(
      "`ref` is missing required columns: ",
      toString(missing_req),
      ". Use `col_map` to name the columns that hold them."
    )
  )

  missing_keep <- setdiff(keep_cols, colnames(ref))
  assertthat::assert_that(
    length(missing_keep) == 0,
    msg = paste0(
      "`keep_cols` refers to columns not in `ref`: ",
      toString(missing_keep)
    )
  )

  ref <- .ts_ref_tidy_text(ref, required, strip_year)
  ref$taxonomicStatus <- tolower(ref$taxonomicStatus)
  ref <- .ts_ref_drop_ranks(ref, drop_ranks)

  cols <- c(required, "taxonRank", .ts_hierarchy_columns())
  out <- ref[, union(intersect(cols, colnames(ref)), keep_cols), drop = FALSE]
  out <- out[!duplicated(out), , drop = FALSE]
  out$taxonID <- .ts_fill_missing_ids(out)
  rownames(out) <- NULL
  if (!is.null(source)) attr(out, "ts_source") <- source
  out
}

# Some databases give no ID to synonyms. Resolving needs every name to have
# one, so make up IDs for these from the content of the row, not its position,
# so that the same name gets the same ID in any subset of the table (or in
# another version of it): "taxastand:<acceptedNameUsageID>:<scientificName>",
# with the spaces of the name replaced by "_".
# If two rows would get the same ID, the later ones get a suffix ("-2", ...).
.ts_fill_missing_ids <- function(out) {
  id <- out$taxonID
  no_id <- is.na(id)
  if (!any(no_id)) {
    return(id)
  }
  acc <- out$acceptedNameUsageID[no_id]
  made_up <- paste0(
    "taxastand:", ifelse(is.na(acc), "", paste0(acc, ":")),
    gsub("\\s+", "_", out$scientificName[no_id])
  )
  n <- stats::ave(seq_along(made_up), made_up, FUN = seq_along)
  made_up[n > 1] <- paste0(made_up[n > 1], "-", n[n > 1])
  id[no_id] <- made_up
  id
}

# Empty strings are missing values; drop the rows with no name, and put the
# author after the name unless the name has it already
.ts_ref_tidy_text <- function(ref, required, strip_year = TRUE) {
  chr_cols <- intersect(
    c(
      required, "scientificNameAuthorship", "taxonRank",
      .ts_hierarchy_columns()
    ),
    colnames(ref)
  )
  for (col in chr_cols) {
    v <- trimws(as.character(ref[[col]]))
    v[!is.na(v) & !nzchar(v)] <- NA_character_
    ref[[col]] <- v
  }

  ref <- ref[!is.na(ref$scientificName), , drop = FALSE]

  # Some sources (NCBI) end the author with the year, e.g. "C.Presl, 1836".
  # Names are usually written without it, so it would stop them from matching:
  # remove it from every table, unless `strip_year` is FALSE.
  if (strip_year) {
    year <- ",\\s*[0-9]{4}[a-z]?$"
    ref$scientificName <- sub(year, "", ref$scientificName)
    if ("scientificNameAuthorship" %in% colnames(ref)) {
      ref$scientificNameAuthorship <- sub(
        year, "", ref$scientificNameAuthorship
      )
    }
  }

  if ("scientificNameAuthorship" %in% colnames(ref)) {
    auth <- ref$scientificNameAuthorship
    add <- !is.na(auth) & !endsWith(ref$scientificName, auth)
    add[is.na(add)] <- FALSE
    ref$scientificName[add] <- paste(ref$scientificName[add], auth[add])
  }
  ref
}

# Lower-case the ranks and remove the rows with the ranks in `drop_ranks`
.ts_ref_drop_ranks <- function(ref, drop_ranks) {
  if ("taxonRank" %in% colnames(ref)) {
    ref$taxonRank <- tolower(ref$taxonRank)
    ref <- ref[is.na(ref$taxonRank) | !ref$taxonRank %in% tolower(drop_ranks), ,
      drop = FALSE
    ]
  }
  ref
}

#' Ranks above species
#'
#' The ranks that are dropped by default (the `drop_ranks` argument of
#' \code{\link{ts_format_ref}()} and \code{\link{ts_load_ref}()}): kingdom to
#' genus, and the ranks between them such as subfamily, tribe, section and
#' series.
#'
#' @return Character vector of rank names, in lower case.
#' @export
#' @examples
#' ts_ranks_above_species()
#'
#' # Also drop another rank, e.g., a rank that a database uses above species
#' c(ts_ranks_above_species(), "cultivar group")
ts_ranks_above_species <- function() {
  c(
    "domain", "superkingdom", "kingdom", "subkingdom", "infrakingdom",
    "superphylum", "phylum", "division", "subphylum", "subdivision",
    "infraphylum", "superclass", "class", "subclass", "infraclass",
    "subterclass", "parvclass", "superorder", "order", "suborder", "infraorder",
    "parvorder", "superfamily", "epifamily", "family", "subfamily",
    "infrafamily", "supertribe", "tribe", "subtribe", "infratribe", "genus",
    "subgenus", "infragenus", "section", "subsection", "series", "subseries",
    "superspecies", "species group", "species subgroup"
  )
}

# Rename the columns of `ref` to Darwin Core names using `col_map` (see
# ts_format_ref()). Used by ts_format_ref() and ts_subset_ref().
.ts_apply_col_map <- function(x, col_map) {
  assertthat::assert_that(is.null(col_map) || (
    is.character(col_map) && !is.null(names(col_map)) &&
      all(nzchar(names(col_map))) && !anyNA(col_map)
  ), msg = "`col_map` must be a named character vector")
  if (is.null(col_map)) {
    return(x)
  }
  missing_cols <- setdiff(col_map, colnames(x))
  assertthat::assert_that(
    length(missing_cols) == 0,
    msg = paste0(
      "`col_map` refers to columns not in `ref`: ",
      toString(missing_cols)
    )
  )
  # the mapped column replaces any column that already has the Darwin Core name
  renamed <- x[, unname(col_map), drop = FALSE]
  colnames(renamed) <- names(col_map)
  cbind(x[, setdiff(colnames(x), names(col_map)), drop = FALSE], renamed)
}

# Columns that give the hierarchy of a name; kept by the formatting function
# and used by the subsetting function
.ts_hierarchy_columns <- function() {
  # nolint start: object_usage_linter.
  c(.ts_subset_rank_columns(), "parentNameUsageID")
  # nolint end
}
