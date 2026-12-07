#' Parse taxonomic names
#'
#' Parses scientific names into their component parts (genus, species, variety,
#' author, etc).
#'
#' @param taxa Character vector; taxon names to be parsed. Missing values not
#' allowed. Must all be unique.
#' @param tbl_out Logical vector of length 1; should a tibble be returned?
#' If `FALSE` (default), output will be a data.frame. This argument can
#' be controlled via the option `ts_tbl_out`; see Examples.
#' @param quiet Logical; if TRUE, suppress warning messages that would normally
#' be issued. Superseded by the option `taxastand.verbosity` (see
#' \code{\link{taxastand-package}}), which also works for
#' \code{\link{ts_match_names}()} and \code{\link{ts_resolve_names}()}.
#' @param strip_qualifiers Logical; if `TRUE` (default), remove standalone
#' open-nomenclature qualifiers (`cf.` and `aff.`, as reviewed by Sigovini,
#' Keppel, and Tagliapietra (2016); see References) from names before
#' parsing, so e.g. `"Tectaria cf. crenata"` parses the same as `"Tectaria
#' crenata"` instead of mis-capturing the qualifier as the specific epithet.
#' Also strips `s.l.`/`sensu lato` and `s.str.`/`sensu stricto`, an older,
#' separate circumscription convention not covered by that review but
#' included here as a taxastand extension. Without this, a qualifier is read as
#' part of the name: `"Tectaria cf. crenata"` gets the epithet `cf` and the
#' author `. crenata`. Set to `FALSE` to keep the names as written.
#' @param exclude_placeholders Logical; if `TRUE` (default), names that are
#' placeholders for an identification that stopped above species rank (`sp.`,
#' `spp.`, `indet.`, `stet.`, `inc.`, and the long forms of `indet.` and
#' `stet.`; see References) are
#' excluded from the results with a warning, like names that cannot be parsed.
#' Otherwise `"Genus sp."` would be parsed as if `"sp"` were a real specific
#' epithet and could then be fuzzy-matched to unrelated species.
#'
#' @return A dataframe including the following columns.
#' - id: A unique ID assigned to the input name: its position in `taxa`, as a
#' character string. Names that could not be parsed are dropped, so the IDs
#' of the rows that remain are not renumbered (e.g., 1, 2, 4).
#' - name: The input name
#' - genus_hybrid_sign: Hybrid sign for genus
#' - genus_name: Genus name
#' - species_hybrid_sign: Hybrid sign for species
#' - specific_epithet: Specific epithet (name)
#' - infraspecific_rank: Infraspecific rank
#' - infraspecific_epithet: Infraspecific epithet (name)
#' - author: Author of the name, as written (e.g., `(L.) F. Bar`)
#'
#' @references Sigovini, M., Keppel, E., & Tagliapietra, D. (2016). Open
#' Nomenclature in the biodiversity era. Methods in Ecology and Evolution,
#' 7(10), 1217-1225. \doi{10.1111/2041-210X.12594}
#'
#' @export
#' @examples
#' ts_parse_names("Foogenus x barspecies var. foosubsp (L.) F. Bar")
#' ts_parse_names(
#'   "Foogenus x barspecies var. foosubsp (L.) F. Bar",
#'   tbl_out = TRUE
#' )
#'
#' # If you always want tibble output without specifying `tbl_out = TRUE`
#' # every time, set the option:
#' options(ts_tbl_out = TRUE)
#' ts_parse_names("Foogenus x barspecies var. foosubsp (L.) F. Bar")
#' ts_parse_names("Crepidomanes minutum (Blume) K. Iwats.")
#'
#' # Open-nomenclature qualifiers are stripped before parsing by default
#' ts_parse_names("Tectaria cf. crenata")
#' ts_parse_names("Tectaria cf. crenata", strip_qualifiers = FALSE)
#'
ts_parse_names <- function(
  taxa,
  tbl_out = getOption("ts_tbl_out", default = FALSE),
  quiet = FALSE,
  strip_qualifiers = TRUE,
  exclude_placeholders = TRUE
) {
  assertthat::assert_that(
    assertthat::is.flag(tbl_out),
    assertthat::is.flag(strip_qualifiers),
    assertthat::is.flag(exclude_placeholders)
  )

  # Also checks that `taxa` is a character vector with no NAs or duplicates
  # nolint start: object_usage_linter.
  taxa_tbl <- .ts_make_name_df(taxa)
  # nolint end

  # Parse names
  # nolint start: object_usage_linter.
  parsed_names <- .ts_parse_name_strings(taxa_tbl$name, strip_qualifiers)
  # nolint end
  parsed_names$id <- taxa_tbl$id
  parsed_names$fail <- rowSums(!is.na(parsed_names[, .ts_name_parts])) == 0
  parsed_names <- .ts_drop_unparsed(
    parsed_names, taxa_tbl, exclude_placeholders, quiet
  )

  # Return parsed names as dataframe or tibble
  results <- parsed_names[, c("name", "id", .ts_name_parts)]

  if (isTRUE(tbl_out)) {
    return(.ts_as_tibble(results))
  }

  results
}

# The parts of a name, in the order of the parser output
.ts_name_parts <- c(
  "genus_hybrid_sign",
  "genus_name",
  "species_hybrid_sign",
  "specific_epithet",
  "infraspecific_rank",
  "infraspecific_epithet",
  "author"
)

# Remove the names that failed to parse and the placeholders (with a warning
# unless `quiet`), and add back in the original name
.ts_drop_unparsed <- function(parsed_names, taxa_tbl, exclude_placeholders,
                              quiet) {
  # Placeholder names (e.g. "Genus sp.") are not species names: exclude them
  placeholder <- rep(FALSE, nrow(parsed_names))
  if (exclude_placeholders) {
    orig_name <- taxa_tbl$name[match(parsed_names$id, taxa_tbl$id)]
    placeholder <- .ts_is_placeholder(orig_name) & !parsed_names$fail
    if (any(placeholder) && !quiet) {
      .ts_warn(
        "The following names are placeholders for an identification above ",
        "species rank and are excluded from results: ",
        toString(orig_name[placeholder])
      )
    }
    parsed_names$fail <- parsed_names$fail | placeholder
  }

  # Early exit if everything failed
  assertthat::assert_that(
    !all(parsed_names$fail),
    msg = "No names could be successfully parsed"
  )

  # Emit warning for failures
  unparsed <- parsed_names$fail & !placeholder
  if (any(unparsed) && !quiet) {
    failed_ids <- parsed_names$id[unparsed]
    failed_names <- toString(taxa_tbl$name[taxa_tbl$id %in% failed_ids])
    .ts_warn(
      "The following names could not be parsed and are excluded from results: ",
      failed_names
    )
  }

  # Add back in original name
  parsed_names$name <- taxa_tbl$name[match(parsed_names$id, taxa_tbl$id)]

  # Remove failures, drop "fail" column
  parsed_names <- parsed_names[!parsed_names$fail, ]
  parsed_names$fail <- NULL
  parsed_names
}

# Tokens marking an identification that stopped above species rank (open
# nomenclature; Sigovini et al. 2016): sp./spp., inc., indet./
# indeterminabilis, stet./stetit. Whole whitespace-delimited tokens only.
# Not "incerta": it is also a genuine epithet (Dryopteris incerta).
.ts_placeholder_re <- paste0(
  "(?<=\\s)(",
  "spp?\\.?|inc\\.?|indet\\.?|indeterminabilis|stet\\.?|stetit",
  ")(?=\\s|$)"
)

.ts_is_placeholder <- function(x) {
  grepl(.ts_placeholder_re, x, perl = TRUE)
}
