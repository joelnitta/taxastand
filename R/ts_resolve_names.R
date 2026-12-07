#' Resolve synonyms in taxonomic names
#'
#' After matching taxonomic names to a reference, some may match synonyms. This
#' function resolves synonyms to their accepted names.
#'
#' `query` can take as input either a character vector of taxonomic names, or
#' the output of \code{\link{ts_match_names}()}. If the former, it will run
#' \code{\link{ts_match_names}()} to match the query to `ref`, then
#' resolve synonyms. If the latter, the scientific names in `ref`
#' should be the same used as reference with \code{\link{ts_match_names}()}
#' (this is not checked).
#'
#' If multiple queries will be made against the same large reference (e.g., a
#' database such as World Flora Online), prepare it once with
#' \code{\link{ts_optimize_ref}()} and use the result as `ref`,
#' so that the reference is not parsed again on every call.
#'
#' `ref` must be taxonomic data adhering to the [Darwin Core standard](https://dwc.tdwg.org/terms/#taxon).
#' Darwin Core includes many terms, but only four (`taxonID`,
#' `acceptedNameUsageID`, `taxonomicStatus`, and `scientificName`) are required
#' for this function.
#'
#' @param query Character vector or dataframe; taxonomic names to be resolved.
#'   If a character vector, missing values not allowed and all values must be
#'   unique. If a dataframe, should be taxonomic names matched with
#'   \code{\link{ts_match_names}()}.
#' @param ref Dataframe; reference taxonomic data adhering to the
#'   [Darwin Core standard](https://dwc.tdwg.org/terms/#taxon) with the
#'   following columns:
#' - `taxonID`: [Unique identifier for each taxon](https://dwc.tdwg.org/terms/#dwc:taxonID).
#' - `acceptedNameUsageID`: If the taxon is a synonym, the [unique identifier for the accepted name](https://dwc.tdwg.org/terms/#dwc:acceptedNameUsageID)
#' - `taxonomicStatus`: [The status of the use of the `scientificName` as a label for the taxon](https://dwc.tdwg.org/terms/#dwc:taxonomicStatus).
#' - `scientificName`: [The full scientific name of the taxon](https://dwc.tdwg.org/terms/#dwc:scientificName),
#' with authorship and date information if known.
#'
#' Can also be the output of \code{\link{ts_optimize_ref}()} applied to
#' such a dataframe, which saves the work of preparing the reference when
#' resolving several times against the same large reference.
#' @param max_dist Max Levenshtein distance to allow during fuzzy matching
#' (total insertions, deletions and substitutions). The distance is computed on
#' the whole name, including the author string, after removing punctuation and
#' converting to lower case. Default: 3.
#' @param max_dist_genus Max Levenshtein distance between the genus of a query
#' and a genus in the reference, for correcting misspelled genera. Only used
#' for queries whose genus is not in the reference; the candidates are then the
#' names in reference genera within this distance, and the whole name (or the
#' canonical name, for a query without an author) must still be within
#' `max_dist`. Matches have the type `fuzzy_genus`. Set to 0 to turn
#' genus-level fuzzy matching off. See \code{\link{ts_match_names}()}.
#' Default: 2.
#' @param transpositions Logical; count a swap of two adjacent letters (e.g.
#' `Qurecus` for `Quercus`, a common typing error) as one edit instead of two
#' when computing fuzzy-match distances (optimal string alignment distance
#' rather than plain Levenshtein distance). Set to `FALSE` for plain
#' Levenshtein distance, which is somewhat faster. See
#' \code{\link{ts_match_names}()}. Default: `FALSE`.
#' @param match_canon Logical; Allow a "canonical name" match if only the genus,
#' species epithet, and infraspecific epithet (if present) match exactly.
#' Default: to not allow such a match (`FALSE`).
#' @param match_autonyms Logical; match autonyms (names whose specific epithet
#' and infraspecific epithet are the same) with the species name. For more
#' information, see \code{\link{ts_match_names}()}. Default: `FALSE`.
#' @param match_autonyms_exclude Character vector; taxonomic names to exclude
#' from `match_autonyms`. Any names used must match those in `query` exactly, or
#' they won't be excluded.
#' @param ref_taxonomy Alias of `ref`, the name used before taxastand 3.0.0; it
#'   will be deprecated in a future version.
#' @param collapse_infra,collapse_infra_exclude Aliases of `match_autonyms` and
#' `match_autonyms_exclude`, kept so that existing code keeps working.
#' @param match_no_auth Alias of `match_canon`, kept so that existing code keeps
#' working. It was an option of earlier versions that `match_canon` now covers;
#' note that `match_canon` also allows canonical-name matches for queries that
#' have an author.
#' @param tbl_out Logical vector of length 1; should a tibble be returned?
#' If `FALSE` (default), output will be a data.frame. This argument can
#' be controlled via the option `ts_tbl_out`; see Examples.
#' @param strip_qualifiers Logical; if `TRUE`, remove standalone
#' open-nomenclature qualifiers (`cf.`, `aff.`, `s.l.`/`sensu lato`,
#' `s.str.`/`sensu stricto`) from names before parsing. See
#' \code{\link{ts_parse_names}()} and its References section. Only has an
#' effect when `query` is a character vector. Default: `FALSE`.
#' @param exclude_placeholders Logical; exclude placeholder names such as
#' `"Genus sp."` or `"Genus indet."` (identification stopped above species
#' rank) with a warning, instead of matching them as if they were species. See
#' \code{\link{ts_parse_names}()}. Only has an effect when `query` is a
#' character vector. Default: `TRUE`.
#' @param closest_only Logical; for each query with fuzzy matches, keep only
#' the fuzzy hits at the smallest distance (ties are all kept, so real ambiguity
#' still shows) and drop the more distant ones, which can be unrelated names
#' when epithets are short. Default: `FALSE`.
#' @param manual_match Optional. Dataframe of manually matched names with
#' columns `query` and `match`, as in \code{\link{ts_match_names}()}. Only used
#' when `query` is a character vector (a `query` that is already matched has
#' its manual matches in it).
#' @return Dataframe; results of resolving synonyms in matched taxonomic names.
#' Includes the following columns:
#' - `query`: Query name
#' - `resolved_name`: Accepted name after resolving synonyms
#' - `matched_name`: Name matched to query
#' - `resolved_status`: Taxonomic status of the resolved name (same as
#'   `taxonomicStatus` in `ref`)
#' - `matched_status`: Taxonomic status of the matched name (same as
#'   `taxonomicStatus` in `ref`)
#' - `match_type`: Type of match (see the "Match types" section of
#'   \code{\link{ts_match_names}()})
#' - `dist`: Edit distance between the query and the matched name for fuzzy
#'   matches, `NA` otherwise
#' - `match_side`: Which name had the element that the match type ignored
#'   (`query`, `reference` or `both`), `NA` when not applicable (see
#'   \code{\link{ts_match_names}()})
#' - `needs_review`: `TRUE` if the match type should be checked before use
#'   (see the table in the "Match types" section of
#'   \code{\link{ts_match_names}()}), or if the name was not resolved;
#'   `FALSE` if not
#'
#' Names that could not be matched or resolve to multiple, different synonyms
#' have `NA` for `resolved_name`.
#'
#' @references Sigovini, M., Keppel, E., & Tagliapietra, D. (2016). Open
#' Nomenclature in the biodiversity era. Methods in Ecology and Evolution,
#' 7(10), 1217-1225. \doi{10.1111/2041-210X.12594}
#'
#' @export
#' @examples
#' # Load reference taxonomy in Darwin Core format
#' data(filmy_taxonomy)
#'
#' ts_resolve_names("Gonocormus minutum", filmy_taxonomy)
#' # If you always want tibble output without specifying `tbl_out = TRUE`
#' # every time, set the option:
#' options(ts_tbl_out = TRUE)
#' ts_resolve_names("Gonocormus minutum", filmy_taxonomy)
#'
ts_resolve_names <- function(
  query,
  ref,
  max_dist = 3,
  max_dist_genus = 2,
  transpositions = FALSE,
  match_canon = FALSE,
  match_autonyms = FALSE,
  match_autonyms_exclude = NULL,
  tbl_out = getOption("ts_tbl_out", default = FALSE),
  strip_qualifiers = FALSE,
  exclude_placeholders = TRUE,
  closest_only = FALSE,
  manual_match = NULL,
  collapse_infra = NULL,
  collapse_infra_exclude = NULL,
  ref_taxonomy = NULL,
  match_no_auth = NULL
) {
  match_canon <- .ts_alias_match_no_auth(
    match_canon, match_no_auth, missing(match_canon)
  )
  ref <- .ts_alias(ref, ref_taxonomy, missing(ref), "ref", "ref_taxonomy")
  match_autonyms <- .ts_alias(
    match_autonyms, collapse_infra, missing(match_autonyms),
    "match_autonyms", "collapse_infra"
  )
  match_autonyms_exclude <- .ts_alias(
    match_autonyms_exclude, collapse_infra_exclude,
    missing(match_autonyms_exclude),
    "match_autonyms_exclude", "collapse_infra_exclude"
  )
  ref_parts <- .ts_resolve_check(
    query, ref, match_autonyms_exclude, tbl_out, strip_qualifiers, closest_only
  )

  match_results <- .ts_resolve_get_matches(
    query, ref_parts$ref_names, closest_only, max_dist, max_dist_genus,
    transpositions, match_canon, match_autonyms, match_autonyms_exclude,
    strip_qualifiers, exclude_placeholders, manual_match
  )
  results <- .ts_resolve_matches(match_results, ref_parts$ref_df)

  # Return as tibble or dataframe
  if (isTRUE(tbl_out)) {
    return(.ts_as_tibble(results))
  }

  results
}

# The matches of `query`: match the names first if it is a character vector
# (the other arguments are those of ts_match_names()), else it has been matched
# already. Add the edit distance (missing if the matches did not include it),
# and keep only the closest fuzzy matches if `closest_only`.
.ts_resolve_get_matches <- function(query, ref_names, closest_only, max_dist,
                                    max_dist_genus, transpositions, match_canon,
                                    match_autonyms, match_autonyms_exclude,
                                    strip_qualifiers, exclude_placeholders,
                                    manual_match = NULL) {
  if (!is.null(manual_match) && !is.character(query)) {
    stop("manual_match can only be used when `query` is a character vector",
         call. = FALSE)
  }
  if (is.character(query)) {
    match_results <- ts_match_names(
      query = query, ref = ref_names, max_dist = max_dist,
      max_dist_genus = max_dist_genus, transpositions = transpositions,
      match_canon = match_canon, match_autonyms = match_autonyms,
      match_autonyms_exclude = match_autonyms_exclude,
      strip_qualifiers = strip_qualifiers,
      exclude_placeholders = exclude_placeholders,
      manual_match = manual_match
    )
  } else {
    match_results <- query # already matched with ts_match_names()
  }
  if (!"dist" %in% colnames(match_results)) {
    assertthat::assert_that(
      !closest_only,
      msg = "closest_only needs a `dist` column in the matched query"
    )
    match_results$dist <- NA_integer_
  }
  if (!"match_side" %in% colnames(match_results)) {
    match_results$match_side <- NA_character_
  }
  if (closest_only) {
    match_results <- .ts_closest_fuzzy(match_results)
  }
  match_results
}

# Check the input of ts_resolve_names(); return the reference as a dataframe
# (`ref_df`) and as what ts_match_names() takes (`ref_names`)
.ts_resolve_check <- function(query, ref, match_autonyms_exclude, tbl_out,
                              strip_qualifiers, closest_only) {
  assertthat::assert_that(
    is.character(query) | inherits(query, "data.frame"),
    msg = "query must be of class 'data.frame' or a character vector"
  )
  assertthat::assert_that(
    inherits(ref, "data.frame") | inherits(ref, "ts_reference"),
    msg = paste(
      "ref must be of class 'data.frame'",
      "or the output of ts_optimize_ref()"
    )
  )
  if (inherits(ref, "ts_reference")) {
    ref_names <- ref
    ref_df <- ref$taxonomy
    assertthat::assert_that(
      all(c("taxonID", "acceptedNameUsageID", "taxonomicStatus") %in%
        colnames(ref_df)),
      msg = paste(
        "ref was prepared from names only; prepare a Darwin Core",
        "data.frame with ts_optimize_ref() to resolve synonyms"
      )
    )
  } else {
    ref_df <- ref
    ref_names <- unique(ref_df$scientificName)
  }
  assertthat::assert_that(
    assertthat::is.flag(tbl_out),
    assertthat::is.flag(strip_qualifiers),
    assertthat::is.flag(closest_only), assertthat::noNA(closest_only)
  )
  if (!is.null(match_autonyms_exclude)) {
    assertthat::assert_that(is.character(match_autonyms_exclude))
  }
  list(ref_df = ref_df, ref_names = ref_names)
}

# Resolve matched names to accepted names: classify the matches, then take the
# successes (a single match to an accepted name or to synonyms of one accepted
# name) and the failures (everything else)
.ts_resolve_matches <- function(match_results, ref_df) {
  # nolint start: object_usage_linter.
  match_results_classified <- .ts_classify_result(match_results)
  # nolint end
  match_results_classified <- match_results_classified[
    , c("query", "reference", "match_type", "dist", "match_side", "result_type")
  ]
  ref_info <- data.frame(
    scientificName = ref_df$scientificName,
    taxonID = ref_df$taxonID,
    acceptedNameUsageID = ref_df$acceptedNameUsageID,
    taxonomicStatus = ref_df$taxonomicStatus
  )
  classified <- .ts_join(
    match_results_classified, ref_info, "reference", "scientificName"
  )

  success <- rbind(
    .ts_resolve_accepted(classified),
    .ts_resolve_synonyms(classified, ref_info, ref_df)
  )

  # anything else is a failure
  failure <- classified[!classified$query %in% success$query, , drop = FALSE]
  failure <- data.frame(
    query = failure$query,
    resolved_name = rep(NA_character_, nrow(failure)),
    matched_name = failure$reference,
    resolved_status = rep(NA_character_, nrow(failure)),
    matched_status = failure$taxonomicStatus,
    match_type = failure$match_type,
    dist = failure$dist,
    match_side = failure$match_side
  )

  results_raw <- rbind(success, failure)
  assertthat::assert_that(
    all(results_raw$query %in% match_results$query),
    msg = "query values in results must all be present in match_results"
  )
  assertthat::assert_that(
    all(match_results$query %in% results_raw$query),
    msg = "query values in match_results must all be present in results"
  )
  results <- results_raw[
    , c(
      "query", "resolved_name", "matched_name", "resolved_status",
      "matched_status", "match_type", "dist", "match_side"
    )
  ]
  rownames(results) <- NULL
  # a name that was not resolved needs attention too
  results$needs_review <- is.na(results$resolved_name) |
    results$match_type %in% .ts_review_types
  results
}

# Single matches to an accepted name (success type 1). Accepted names have
# either no acceptedNameUsageID or one that is the same as taxonID.
.ts_resolve_accepted <- function(classified) {
  aid <- classified$acceptedNameUsageID
  tid <- classified$taxonID
  is_accepted <- (is.na(aid) | aid == "" | tid == aid) &
    classified$result_type == "single_match"
  accepted <- classified[!is.na(is_accepted) & is_accepted, , drop = FALSE]
  data.frame(
    query = accepted$query,
    resolved_name = accepted$reference,
    matched_name = accepted$reference,
    resolved_status = accepted$taxonomicStatus,
    matched_status = accepted$taxonomicStatus,
    match_type = accepted$match_type,
    dist = accepted$dist,
    match_side = accepted$match_side
  )
}

# Matches to synonyms that all resolve to the same accepted name (success type
# 2). A synonym is anything with an acceptedNameUsageID that is not the taxonID.
.ts_resolve_synonyms <- function(classified, ref_info, ref_df) {
  aid <- classified$acceptedNameUsageID
  tid <- classified$taxonID
  is_syn <- !is.na(aid) & aid != "" & aid != tid
  syn <- classified[!is.na(is_syn) & is_syn, , drop = FALSE]
  syn <- .ts_join(
    syn,
    data.frame(
      acceptedNameUsageID = ref_info$taxonID,
      resolved_name = ref_df$scientificName,
      resolved_status = ref_df$taxonomicStatus
    ),
    "acceptedNameUsageID", "acceptedNameUsageID"
  )
  # Count of number of resolved, accepted names per query; only keep those
  # that resolve to the same name. A query that also matched an accepted name
  # counts that name too, so "accepted name + synonym of another name" is
  # ambiguous (a failure), not silently resolved to the synonym.
  acc <- classified[
    !is_syn %in% TRUE & classified$result_type == "mult_match" &
      classified$query %in% syn$query, ,
    drop = FALSE
  ]
  all_resolved <- data.frame(
    query = c(syn$query, acc$query),
    resolved_name = c(syn$resolved_name, acc$reference)
  )
  n_by_query <- tapply(
    all_resolved$resolved_name, all_resolved$query,
    function(z) length(unique(z))
  )
  n_resolved <- n_by_query[syn$query]
  syn <- syn[n_resolved == 1, , drop = FALSE]
  data.frame(
    query = syn$query,
    resolved_name = syn$resolved_name,
    matched_name = syn$reference,
    resolved_status = syn$resolved_status,
    matched_status = syn$taxonomicStatus,
    match_type = syn$match_type,
    dist = syn$dist,
    match_side = syn$match_side
  )
}

# Keep, for each query, only the fuzzy matches at the smallest distance
.ts_closest_fuzzy <- function(match_results) {
  fuzzy <- grepl("^fuzzy", match_results$match_type)
  min_dist <- stats::ave(
    ifelse(fuzzy, match_results$dist, NA_integer_), match_results$query,
    FUN = function(x) if (all(is.na(x))) NA_integer_ else min(x, na.rm = TRUE)
  )
  keep <- !fuzzy | (!is.na(match_results$dist) & match_results$dist == min_dist)
  out <- match_results[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}
