# ---- R/genus_filter.R
# Genus pre-filter for the reference
#
# Every key used by the matcher embeds the genus, and fuzzy matching only
# compares names within a genus, so reference names whose genus cannot match
# any query genus can never match. Dropping them before parsing and key
# building is a large speed-up when the reference is much bigger than the set
# of query genera.
#
# Genera are compared in normalized form (.ts_depunct(): lower-cased,
# punctuation and diacritics removed), which is how the matcher's keys compare
# them, so the filter keeps everything that could match under those keys.

# Normalized genus keys to keep, given the parsed query. This is the single
# place to extend the set of genera considered. Query genera that are not in
# the reference are fuzzy-matched to reference genera within `max_dist_genus`
# (see .ts_match_parsed()), so those neighboring genera are kept too.
.ts_genus_keep_keys <- function(query_parsed_df, ref_genus_keys = NULL,
                                max_dist_genus = 0) {
  genera <- query_parsed_df$genus_name
  # nolint start: object_usage_linter.
  keys <- unique(.ts_depunct(genera[!is.na(genera)]))
  # nolint end
  if (max_dist_genus > 0 && length(ref_genus_keys)) {
    ref_genus_keys <- unique(ref_genus_keys)
    missing <- setdiff(keys, ref_genus_keys)
    for (g in missing) {
      d <- as.integer(utils::adist(g, ref_genus_keys))
      keys <- c(keys, ref_genus_keys[!is.na(d) & d <= max_dist_genus])
    }
    keys <- unique(keys)
  }
  keys
}

# Cheap genus key from a raw (unparsed) name: its first word, ignoring a
# leading hybrid sign, normalized with .ts_depunct().
.ts_raw_genus_key <- function(x) {
  # nolint start: object_usage_linter.
  .ts_depunct(sub(
  # nolint end
    "^[[:space:]]*(?:\u00d7[[:space:]]*|x[[:space:]]+)?([^[:space:]]*).*$",
    "\\1", x,
    perl = TRUE
  ))
}

# Subset a parsed reference data frame to those that could match a query genus
.ts_filter_parsed_reference <- function(ref_parsed_df, keep_keys) {
  # nolint start: object_usage_linter.
  ref_parsed_df[.ts_depunct(ref_parsed_df$genus_name) %in% keep_keys, ]
  # nolint end
}

# Zero-row parsed-names data frame (same columns as ts_parse_names() output),
# used when no reference name is in a query genus
.ts_empty_parsed_df <- function() {
  data.frame(
    name = character(),
    id = character(),
    genus_hybrid_sign = character(),
    genus_name = character(),
    species_hybrid_sign = character(),
    specific_epithet = character(),
    infraspecific_rank = character(),
    infraspecific_epithet = character(),
    author = character(),
    stringsAsFactors = FALSE
  )
}

# ---- R/match_helpers.R
# Name matching: match query names to reference names in stages, from the
# strictest rule (an exact match) to the loosest (fuzzy matching).
#
# Copyright (c) Cam Webb, 2018 (taxon-tools, GPL-3), and Joel Nitta, 2026.
# This file is part of taxastand, licensed under GPL-3 (see LICENSE.md). The
# staged approach was ported from taxon-tools and has since been changed and
# extended here.
#
# Input is a data frame of parsed names, as made by ts_parse_names(): the
# columns id, genus_hybrid_sign, genus_name, species_hybrid_sign,
# specific_epithet, infraspecific_rank, infraspecific_epithet and author.
# Output is the 18-field result format documented in ts_match_names().
#
# Fuzzy matching uses base adist() (Levenshtein distance); a pair is a fuzzy
# match when the distance is <= max_dist.

# Collapse internal, leading and trailing spaces. Needed
# because `query` and `ref` can be parsed data frames edited by the user, whose
# fields may contain stray spaces (test-legacy-behaviors.R).
.ts_clean_spaces <- function(x) {
  gsub("^ +| +$", "", gsub(" {2,}", " ", x, perl = TRUE), perl = TRUE)
}

# Fold the standard Latin orthographic variants of an epithet to one spelling
# (ICN Art. 60-61 variants): ae/oe -> e, y -> i, ph -> f, rh -> r, th -> t and
# a final ii -> i. `x` must already be depunctuated (lower-case ASCII), so e.g.
# "sylvestris" and "silvestris" both become "silvestris".
.ts_fold_orthography <- function(x) {
  x <- gsub("ae|oe", "e", x, perl = TRUE)
  x <- gsub("ii$", "i", x, perl = TRUE)
  x <- gsub("y", "i", x, fixed = TRUE)
  x <- gsub("ph", "f", x, fixed = TRUE)
  x <- gsub("rh", "r", x, fixed = TRUE)
  gsub("th", "t", x, fixed = TRUE)
}

# Take the fields the matcher needs from a data frame of parsed names and clean
# them: collapse spaces, and turn missing values into "". The strings "NULL"
# and "\N" (SQL-dump nulls) are kept, as a real value such as an author
# "NULL" must not be erased (#173).
.ts_clean_fields <- function(parsed) {
  assertthat::assert_that(
    inherits(parsed, "data.frame"),
    msg = "df must be of class 'data.frame'"
  )
  needed <- c("id", .ts_name_parts)
  assertthat::assert_that(
    isTRUE(all(needed %in% colnames(parsed))),
    msg = paste0(
      "df must include the following columns: ",
      toString(needed)
    )
  )
  field <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    .ts_clean_spaces(enc2utf8(x))
  }
  list(
    id = enc2utf8(as.character(parsed$id)),
    genus_sign = field(parsed$genus_hybrid_sign),
    genus = field(parsed$genus_name),
    species_sign = field(parsed$species_hybrid_sign),
    epithet = field(parsed$specific_epithet),
    rank = field(parsed$infraspecific_rank),
    infra_epithet = field(parsed$infraspecific_epithet),
    author = field(parsed$author)
  )
}

# The orthographic-variant keys of the records whose epithets contain a letter
# group that .ts_fold_orthography() changes; all other records have the same
# key as `out`, their punct / canon key
.ts_orth_key <- function(out, f, method) {
  i <- grep(
    "ae|oe|y|ph|rh|th|ii", tolower(paste(f$epithet, f$infra_epithet)),
    perl = TRUE
  )
  if (method == "orthvar") {
    out[i] <- paste0(
      # nolint start: object_usage_linter.
      .ts_depunct(paste0(f$genus_sign, f$genus, f$species_sign))[i],
      # nolint end
      .ts_fold_orthography(.ts_depunct(f$epithet[i])),
      .ts_depunct(f$rank[i]),
      .ts_fold_orthography(.ts_depunct(f$infra_epithet[i])),
      .ts_depunct(f$author[i])
    )
  } else {
    out[i] <- paste0(
      # nolint start: object_usage_linter.
      .ts_depunct(f$genus[i]),
      # nolint end
      .ts_fold_orthography(.ts_depunct(f$epithet[i])),
      .ts_fold_orthography(.ts_depunct(f$infra_epithet[i]))
    )
  }
  out
}

# Take the fields the matcher needs from a data frame of parsed names.
# Returns a list of equal-length vectors plus `key(method)`, which computes
# (and memoizes) the comparison key for a match method only when first asked
# for, so a method no query ever reaches costs nothing.
.ts_record_keys <- function(parsed) {
  f <- .ts_clean_fields(parsed)
  author <- f$author
  # all parts of the name, with no author
  name_only <- paste0(
    f$genus_sign, f$genus, f$species_sign, f$epithet, f$rank, f$infra_epithet
  )
  exact <- .ts_clean_spaces(paste(
    f$genus_sign, f$genus, f$species_sign, f$epithet, f$rank, f$infra_epithet,
    author
  ))
  punct_in <- paste0(name_only, author)
  cache <- new.env(parent = emptyenv())

  # .ts_depunct() is a pure function of its input string, so a key that differs
  # from the punct key only for some records is derived from it, re-depuncting
  # just the records whose input string changed.
  derive <- function(new_in) {
    out <- key("punct")
    chg <- new_in != punct_in
    # nolint start: object_usage_linter.
    out[chg] <- .ts_depunct(new_in[chg])
    # nolint end
    out
  }

  key <- function(method) {
    if (!is.null(cache[[method]])) {
      return(cache[[method]])
    }
    val <- switch(method,
      exact = exact,
      # nolint start: object_usage_linter.
      punct = .ts_depunct(punct_in),
      # nolint end
      canon = .ts_depunct(paste0(f$genus, f$epithet, f$infra_epithet)),
      rank = derive(paste0(
        f$genus_sign, f$genus, f$species_sign, f$epithet, f$infra_epithet,
        author
      )),
      basionym = derive(paste0(name_only, sub("^\\([^)]+\\)", "", author))),
      in_author = derive(paste0(name_only, sub(" [iI]n .*$", "", author))),
      # the author after "ex" (who validly published the name); a basionym
      # author in parentheses is kept
      ex_validating = derive(
        paste0(name_only, sub("^(\\([^)]+\\) ?)?(.* )?[eE]x ", "\\1", author))
      ),
      ex_first = derive(
        paste0(name_only, sub(" ([eE]x|[iI]n) .*$", "", author))
      ),
      # gsub(), not sub(): a name can have both a basionym author and an
      # "ex"/"in" citation, and both must go
      basionym_in_ex = derive(
        paste0(name_only, gsub("(^\\([^)]+\\)| ([eE]x|[iI]n) .*$)", "", author))
      ),
      orthvar = .ts_orth_key(key("punct"), f, method),
      canon_orthvar = .ts_orth_key(key("canon"), f, method),
      stop("unknown key method: ", method)
    )
    assign(method, val, envir = cache)
    val
  }

  list(
    id = f$id, genus = f$genus,
    fields = f[c(
      "genus_sign", "genus", "species_sign", "epithet", "rank", "infra_epithet",
      "author"
    )],
    no_auth = (author == ""), auct = grepl("^auct\\.?$", author),
    key = key
  )
}

# Name of each parsed-name field, in record order, as used in the output
# columns (suffixed `_query` / `_ref`)
.ts_field_suffixes <- c(
  "genus_hybrid_sign", "genus_name", "species_hybrid_sign", "specific_epithet",
  "infraspecific_rank", "infraspecific_epithet", "author"
)

# Optimal string alignment distance (Levenshtein plus swaps of two adjacent
# letters) between the characters `a` (a character vector) and the string `b`.
# Row by row; within a row the insertion step, d[j] = min(t[j], d[j - 1] + 1),
# is a running minimum of t[j] - j, which keeps each row vectorised.
.ts_osa <- function(a, b) {
  b <- strsplit(b, "", fixed = TRUE)[[1]]
  n <- length(a)
  m <- length(b)
  if (n == 0L || m == 0L) {
    return(max(n, m))
  }
  j <- seq_len(m)
  idx <- 0:m
  prev2 <- NULL
  prev <- idx
  for (i in seq_len(n)) {
    x <- prev[j + 1L] + 1L
    y <- prev[j] + (a[i] != b)
    t <- x
    lo <- y < x
    t[lo] <- y[lo]
    if (i > 1L && m > 1L) {
      swap <- which(a[i] == b[-m] & a[i - 1L] == b[-1L])
      if (length(swap)) {
        # swap of a[i - 1], a[i] against b[j - 1], b[j], at columns j = swap + 1
        z <- prev2[swap] + 1L
        at <- swap + 1L
        t[at] <- z - (z > t[at]) * (z - t[at])
      }
    }
    cur <- cummin(c(i, t) - idx) + idx
    prev2 <- prev
    prev <- cur
  }
  prev[m + 1L]
}

#' Match taxonomic names
#'
#' Non-interactive all-fuzzy matching of parsed query names against parsed
#' reference names.
#'
#' @param query,ref Data frames of parsed names (see `ts_parse_names()`).
#' @param ref_keys Optional output of `.ts_record_keys()` for the reference
#'   (e.g. memoized by a prepared reference); used instead of `ref`.
#' @param max_dist Integer; max Levenshtein distance for fuzzy matching.
#' @param match_canon Logical; the `-c` option (CFO / canonical-form match).
#' @param max_dist_genus Integer; max Levenshtein distance between the query
#'   genus and a reference genus for genus-level fuzzy matching, used only for
#'   queries whose genus is not in the reference. 0 disables it.
#' @param transpositions Logical; count a swap of two adjacent letters as one
#'   edit (optimal string alignment distance) instead of two (Levenshtein).
#' @return Data frame of character columns, one row per match (a query with
#'   several fuzzy hits gets several rows; an unmatched query gets one row with
#'   `match_type` "no_match"), with the 19 columns documented in
#'   `ts_match_names()` (`id_query`, `id_ref`, `match_type`, `dist` (integer
#'   edit distance of fuzzy hits, else `NA`), `match_side`, then the seven
#'   parsed name fields
#'   suffixed `_query` and `_ref`). Empty values are `NA`.
#' @keywords internal
#' @importFrom stats setNames
#' @importFrom utils adist
#' @noRd
.ts_match_parsed <- function(query, ref, max_dist = 3,
                          match_canon = FALSE,
                          max_dist_genus = 0,
                          transpositions = FALSE, ref_keys = NULL) {
  m <- .ts_new_match(
    query = .ts_record_keys(query),
    ref = if (is.null(ref_keys)) .ts_record_keys(ref) else ref_keys,
    max_dist = as.numeric(max_dist),
    max_dist_genus = as.numeric(max_dist_genus),
    transpositions = transpositions
  )
  # Matching runs in stages, most certain first. Each stage is one rule: it
  # tries only the queries still unmatched (`m$pending`), and the ones it
  # matches get their match type and leave `m$pending`.
  # Exact and rule-based stages
  .ts_stage_same_key(m, "exact", "exact")
  .ts_stage_same_key(m, "punct", "punct")
  .ts_stage_vs_punct(m, "basionym", "basionym")
  .ts_stage_vs_punct(m, "in_author", "in_author")
  .ts_stage_vs_punct(m, "ex_validating", "ex_validating")
  .ts_stage_same_key(m, "ex_validating", "ex_validating", "both")
  .ts_stage_vs_punct(m, "ex_first", "ex_first")
  .ts_stage_same_key(m, "basionym_in_ex", "basionym_in_ex", "both")
  .ts_stage_same_key(m, "rank", "rank")
  .ts_stage_same_key(m, "orthvar", "orthvar")

  .ts_stages_canon_and_fuzzy(m, match_canon)

  .ts_assemble(m)
}

# The stages after the rule-based ones: canonical-name matches (if allowed) and
# fuzzy matches, for what is still unmatched
.ts_stages_canon_and_fuzzy <- function(m, match_canon) {
  qrec <- m$query
  rrec <- m$ref
  # auct.: only a canonical-form match is allowed, else no_match
  allow_canon <- isTRUE(match_canon)
  auct <- m$pending[qrec$auct[m$pending]]
  if (allow_canon && length(auct)) {
    .ts_accept(
      m, auct, .ts_lookup(m, qrec$key("canon")[auct], "canon"),
      "canonical"
    )
  }

  # Fuzzy matching (only if the genus is present in the reference): queries
  # without an author on canonical name, others on the whole name
  others <- m$pending[!qrec$auct[m$pending]]
  others <- others[qrec$genus[others] %in% rrec$genus]
  canon <- others[qrec$no_auth[others]]
  if (length(canon)) .ts_stage_fuzzy_canon(m, canon)
  whole <- others[!qrec$no_auth[others]]
  if (length(whole)) .ts_stage_fuzzy_whole(m, whole)

  # Optional canonical-form match for anything still unmatched
  others <- m$pending[!qrec$auct[m$pending]]
  if (allow_canon && length(others)) {
    .ts_accept(
      m, others, .ts_lookup(m, qrec$key("canon")[others], "canon"),
      "canonical"
    )
  }

  # Genus-level fuzzy matching for queries whose genus is not in the reference
  others <- m$pending[!qrec$auct[m$pending]]
  others <- others[!qrec$genus[others] %in% rrec$genus]
  if (m$max_dist_genus > 0 && length(others)) .ts_stage_fuzzy_genus(m, others)
}

# ---- Matching state and stages -----------------------------------------------
# The state lives in an environment `m` so the stage functions can update the
# per-query results without `<<-`: `res_ids` (list of matched ref IDs),
# `res_type`, `res_side` (which name had the element the rule ignored: "query",
# "reference", "both", or NA), `res_dist` (list of fuzzy distances) and
# `pending` (queries not yet matched).
.ts_new_match <- function(query, ref, max_dist, max_dist_genus,
                          transpositions) {
  m <- new.env(parent = emptyenv())
  m$query <- query
  m$ref <- ref
  m$max_dist <- max_dist
  m$max_dist_genus <- max_dist_genus
  m$transpositions <- transpositions
  n_q <- length(query$id)
  m$res_ids <- vector("list", n_q)
  m$res_type <- rep(NA_character_, n_q)
  m$res_side <- rep(NA_character_, n_q)
  m$res_dist <- vector("list", n_q)
  m$pending <- seq_len(n_q)
  m$genus_rows <- NULL
  m
}

# Ref ids whose `method` key equals each of `qkeys`: a list with one
# character vector per query key (empty if none). Every reference record that
# shares the key is returned, in reference order, so ties are reported rather
# than resolved by an arbitrary choice.
.ts_lookup <- function(m, qkeys, method) {
  # Hash the (few) distinct query keys and probe them with the reference keys,
  # rather than hashing the whole reference
  bk <- m$ref$key(method)
  u <- unique(qkeys)
  i <- match(bk, u)
  hit <- which(!is.na(i))
  groups <- split(m$ref$id[hit], factor(i[hit], levels = seq_along(u)))
  groups[match(qkeys, u)]
}

# Accept matches (not to the query itself) for queries `idx`; `ref_ids` is a
# list of candidate ref IDs per query (see .ts_lookup())
.ts_accept <- function(m, idx, ref_ids, type, side = NA_character_) {
  ref_ids <- Map(
    function(ids, self) unique(ids[ids != self]), ref_ids,
    m$query$id[idx]
  )
  ok <- lengths(ref_ids) > 0L
  if (any(ok)) {
    m$res_ids[idx[ok]] <- ref_ids[ok]
    m$res_type[idx[ok]] <- type
    m$res_side[idx[ok]] <- side
    m$pending <- setdiff(m$pending, idx[ok])
  }
}

# Record several (fuzzy) hits `ids` for query `qi`, with distances `dist`.
# The caller drops the matched queries from `pending` once it has gone through
# all its queries (.ts_sync_pending()), which is much cheaper than doing it for
# every query.
.ts_record_hits <- function(m, qi, ids, type, dist = NULL) {
  m$res_ids[[qi]] <- ids
  m$res_type[qi] <- type
  if (!is.null(dist)) m$res_dist[[qi]] <- dist
}

# Drop queries that have a result from `pending`
.ts_sync_pending <- function(m) {
  m$pending <- m$pending[is.na(m$res_type[m$pending])]
}

# Stage: query[method] key present in the reference
.ts_stage_same_key <- function(m, method, outtype, side = NA_character_) {
  idx <- m$pending
  if (length(idx)) {
    .ts_accept(
      m, idx, .ts_lookup(m, m$query$key(method)[idx], method), outtype, side
    )
  }
}

# Stage: the `method` key of one name equals the punct key of the other, i.e.
# one name has an element that the rule ignores. The side says which: the
# reference (the `method` key of the reference is compared with the punct key
# of the query) or the query.
.ts_stage_vs_punct <- function(m, method, outtype) {
  idx <- m$pending
  if (!length(idx)) {
    return(invisible())
  }
  .ts_accept(
    m, idx, .ts_lookup(m, m$query$key("punct")[idx], method),
    outtype, "reference"
  )
  idx <- m$pending
  if (length(idx)) {
    .ts_accept(
      m, idx, .ts_lookup(m, m$query$key(method)[idx], "punct"),
      outtype, "query"
    )
  }
}

# genus -> reference rows (one per distinct ID), in reference order (so hit
# order does not depend on the arbitrary id strings or on which reference names
# were filtered out); built on first use
.ts_genus_rows <- function(m) {
  if (is.null(m$genus_rows)) {
    first <- !duplicated(m$ref$id)
    m$genus_rows <- split(which(first), m$ref$genus[first])
  }
  m$genus_rows
}

# Edit distance between query key `q` and reference keys `r`: Levenshtein
# (adist), then, if `transpositions`, lowered by one per swap of two adjacent
# letters (optimal string alignment). A swap needs a swapped bigram of `q` to
# occur in `r`; with k such bigrams, OSA >= Levenshtein - k. The exact (slow)
# calculation therefore only runs on pairs where a swap could matter: a
# swapped bigram is present, and OSA could be within max_dist.
#
# Keys whose length differs from `q` by more than max_dist cannot be within
# max_dist edits (each edit, a swap included, changes the length by at most
# one), so they are not compared and their distance is left `NA`; every
# distance that is <= max_dist is unchanged.
.ts_fuzzy_dist <- function(m, q, r) {
  d <- rep(NA_integer_, length(r))
  near <- which(abs(nchar(r) - nchar(q)) <= m$max_dist)
  d[near] <- as.integer(adist(q, r[near]))
  if (!m$transpositions || is.na(q) || nchar(q) < 2L) {
    return(d)
  }
  ch <- strsplit(q, "", fixed = TRUE)[[1]]
  n <- length(ch)
  swapped <- unique(paste0(ch[-1], ch[-n])[ch[-1] != ch[-n]])
  todo <- which(!is.na(d) & d >= 2L & d <= 2 * m$max_dist)
  if (length(swapped) && length(todo)) {
    rt <- r[todo]
    k <- 0L
    for (bg in swapped) k <- k + grepl(bg, rt, fixed = TRUE)
    todo <- todo[k >= 1L & d[todo] - k <= m$max_dist]
    for (i in todo) d[i] <- .ts_osa(ch, r[i])
  }
  d
}

# Reference rows (not the query itself) among `rows`
.ts_not_self <- function(m, rows, qi) {
  rows[m$ref$id[rows] != m$query$id[qi]]
}

# Stage: a query without an author is compared with the reference on canonical
# name (genus + epithet + infraspecific epithet) so that the author string does
# not count towards the distance. All same-genus refs with an identical
# canonical name are returned ("canonical"); failing that, those whose
# canonical name differs only by Latin spelling variants ("orthvar");
# failing that, all within max_dist ("fuzzy_canonical").
.ts_stage_fuzzy_canon <- function(m, idx) {
  rcf <- m$ref$key("canon")
  qcf <- m$query$key("canon")
  orth <- NULL # canonical orthvar keys, built when first needed
  for (qi in idx) {
    rows <- .ts_not_self(m, .ts_genus_rows(m)[[m$query$genus[qi]]], qi)
    if (!length(rows)) next
    d <- .ts_fuzzy_dist(m, qcf[qi], rcf[rows])
    if (any(d == 0L, na.rm = TRUE)) {
      keep <- !is.na(d) & d == 0L
      type <- "canonical"
    } else {
      if (is.null(orth)) {
        orth <- list(
          q = m$query$key("canon_orthvar"), r = m$ref$key("canon_orthvar")
        )
      }
      same <- !is.na(orth$r[rows]) & orth$r[rows] == orth$q[qi]
      if (any(same)) {
        keep <- same
        type <- "orthvar"
      } else {
        keep <- !is.na(d) & d <= m$max_dist
        type <- "fuzzy_canonical"
      }
    }
    if (any(keep)) {
      .ts_record_hits(
        m, qi, m$ref$id[rows][keep], type,
        if (type == "fuzzy_canonical") d[keep]
      )
    }
  }
  .ts_sync_pending(m)
}

# Stage: every same-genus ref within max_dist of the whole (depunctuated) name
.ts_stage_fuzzy_whole <- function(m, idx) {
  rpunct <- m$ref$key("punct")
  qpunct <- m$query$key("punct")
  for (qi in idx) {
    rows <- .ts_not_self(m, .ts_genus_rows(m)[[m$query$genus[qi]]], qi)
    if (!length(rows)) next
    d <- .ts_fuzzy_dist(m, qpunct[qi], rpunct[rows])
    keep <- !is.na(d) & d <= m$max_dist
    if (any(keep)) {
      .ts_record_hits(m, qi, m$ref$id[rows][keep], "fuzzy", d[keep])
    }
  }
  .ts_sync_pending(m)
}

# Stage: the query genus is not in the reference (typically a misspelling).
# Candidates are the names in reference genera within `max_dist_genus` of the
# query genus; they are then compared with the query as in the other fuzzy
# stages (author-less queries on the canonical name, others on the whole name),
# with the total distance, genus edits included, limited by `max_dist`. Match
# type "fuzzy_genus".
.ts_stage_fuzzy_genus <- function(m, idx) {
  ref_genera <- unique(m$ref$genus)
  # nolint start: object_usage_linter.
  ref_genera_key <- .ts_depunct(ref_genera)
  # nolint end
  keys <- list(
    canon = list(q = m$query$key("canon"), r = m$ref$key("canon")),
    whole = list(q = m$query$key("punct"), r = m$ref$key("punct"))
  )
  near <- list()
  for (qi in idx) {
    qg <- m$query$genus[qi]
    if (is.null(near[[qg]])) {
      # nolint start: object_usage_linter.
      d <- as.integer(adist(.ts_depunct(qg), ref_genera_key))
      # nolint end
      near[[qg]] <- ref_genera[!is.na(d) & d <= m$max_dist_genus]
    }
    rows <- unique(unlist(.ts_genus_rows(m)[near[[qg]]], use.names = FALSE))
    rows <- .ts_not_self(m, rows, qi)
    if (!length(rows)) next
    k <- keys[[if (m$query$no_auth[qi]) "canon" else "whole"]]
    d <- .ts_fuzzy_dist(m, k$q[qi], k$r[rows])
    keep <- !is.na(d) & d <= m$max_dist
    if (any(keep)) {
      .ts_record_hits(m, qi, m$ref$id[rows][keep], "fuzzy_genus", d[keep])
    }
  }
  .ts_sync_pending(m)
}

# Combine the per-query results into the output data frame (one row per match;
# unmatched queries get one "no_match" row)
.ts_assemble <- function(m) {
  qrec <- m$query
  rrec <- m$ref
  n_q <- length(qrec$id)
  m$res_ids[m$pending] <- list(NA_character_)
  m$res_type[m$pending] <- "no_match"

  n_hits <- lengths(m$res_ids)
  qi <- rep(seq_len(n_q), n_hits)
  ref_ids <- unlist(m$res_ids, use.names = FALSE)
  type <- rep(m$res_type, n_hits)
  side <- rep(m$res_side, n_hits)
  dist <- unlist(
    lapply(seq_len(n_q), function(i) {
      if (is.null(m$res_dist[[i]])) {
        rep(NA_integer_, n_hits[i])
      } else {
        m$res_dist[[i]]
      }
    }),
    use.names = FALSE
  )
  if (is.null(dist)) dist <- integer(0)

  # Ref row for each matched ID. If an ID is duplicated in the reference,
  # the last record wins.
  ri <- length(rrec$id) + 1L - match(ref_ids, rev(rrec$id))

  na_empty <- function(x) {
    x[!is.na(x) & x == ""] <- NA_character_
    x
  }
  out <- list(
    id_query = qrec$id[qi],
    id_ref = ref_ids,
    match_type = type,
    dist = dist,
    match_side = side
  )
  for (k in seq_along(.ts_field_suffixes)) {
    out[[paste0(.ts_field_suffixes[k], "_query")]] <- qrec$fields[[k]][qi]
  }
  for (k in seq_along(.ts_field_suffixes)) {
    out[[paste0(.ts_field_suffixes[k], "_ref")]] <- rrec$fields[[k]][ri]
  }
  out[-4] <- lapply(out[-4], na_empty)
  as.data.frame(out)
}

# ---- R/parse_helpers.R
# Name parsing: split a scientific name string into genus, epithet,
# infraspecific rank, infraspecific epithet and author.
#
# Copyright (c) Cam Webb, 2018 (taxon-tools, GPL-3), and Joel Nitta, 2026.
# This file is part of taxastand, licensed under GPL-3 (see LICENSE.md). The
# parsing pattern and its checks were ported from taxon-tools and have since
# been changed and extended here.
#
# Non-ASCII characters in the regexes are written as \u escapes so this source
# stays ASCII and portable; the inline comments say which character each
# escape stands for.
#
# The main parsing regex is applied with perl = TRUE: PCRE's greedy
# left-to-right matching assigns the capture groups as intended for this
# (intentionally ambiguous) pattern, whereas R's TRE engine assigns them
# differently. The "(*UCP)" verb keeps POSIX classes such as [:alnum:]
# Unicode-aware, so accented author names are captured. Input is normalized to
# UTF-8 first.
#
# The regex accepts the ligature \ufb02 in epithets and e-diaeresis in genus
# names; both parse correctly and are pinned in test-legacy-behaviors.R.
#
# Character classes reused below put the hyphen last, so it is a literal
# hyphen in both PCRE and TRE:
#   \u00d7 = MULTIPLICATION SIGN (hybrid mark), \u00eb = e-diaeresis,
#   \ufb02 = LATIN SMALL LIGATURE FL, \u2019 = RIGHT SINGLE QUOTATION MARK

# Words that begin an author string although they are lowercase (#170). IPNI
# author standard forms (65,409 authors, 2026-11) begin with de, van, d', del,
# den, du, la, da, ten, von, di, ter or hort.; but queries need not come from
# IPNI, so the list also has the other common particles of European names
# (Romance, Germanic, Dutch, Scandinavian), and "der"/"den" for chains such as
# "van der Werff". "auct." (auctorum) is added, and the citation words "ex",
# "sensu", "non" and "nec", which also begin the author in some names (`ex
# DC.`, `sensu Pruski`; about 180 WFO names). They are nomenclatural, so they
# are kept in the author (#174).
#
# Why a list is needed: without it, the infraspecific epithet group of the
# regex below would take a lowercase author word as an epithet. The list is
# closed, so that only these words are treated this way: a lowercase word counts
# as a particle only when a capital letter or "(" follows it, with or without a
# space ("duQuesnay"), or when nothing follows it (such a name is then
# rejected: see .ts_parse_failed()).
.ts_particles <- paste(
  c(
    "de", "del", "della", "dell", "dei", "degli", "di", "da", "das", "dos",
    "do", "du", "des", "van", "von", "vom", "der", "den", "ter", "ten", "te",
    "la", "las", "le", "les", "lo", "los", "el", "af", "zu", "zur",
    # citation words that begin an author: "ex DC.", "sensu Smith", "non L.",
    # "in Piper" (IPNI writes the author this way when the first is unknown)
    "ex", "in", "sensu", "non", "nec"
  ),
  collapse = "|"
)
.ts_particle_chain <- paste0(
  "(?:", .ts_particles, ")(?: (?:", .ts_particles, "))*"
)
.ts_author_particles <- paste0(
  "(?:", .ts_particle_chain, "(?: (?:[[:upper:]]|\\()|(?=[[:upper:]])|$)",
  "|d['\u2019]|d (?=[[:upper:]])|(?:auctt?|hort)\\.)"
)

# The single large parsing regex. Groups:
#   1 genus hybrid | 2 genus | 3 species hybrid | 4 species |
#   5 infraspecific rank | 6 infraspecific epithet | 7 author string
.ts_parse_re <- paste0(
  "(*UCP)", # Unicode-aware POSIX classes
  "^([\u00d7xX]?) ?", # 1 genus hybrid sign
  "([A-Z][a-z\u00eb-]+) ?", # 2 genus name
  "([\u00d7xX]? |[\u00d7X]?) ?", # 3 species hybrid sign
  "([a-z\ufb02-][a-z\ufb02-]+)? ?", # 4 specific epithet
  # 5 rank
  "(var\\.|f\\.|forma|subf\\.|taxon|fo\\.|subsp\\.|prol\\.|nothovar\\.|",
  "lus\\.|\\[infrasp\\.unranked\\])? ?",
  "(?!", .ts_author_particles, ")([a-z\ufb02_-]+)? ?", # 6 infraspecific epithet
  # 7 author: ']' placed first (literal), '-' last (literal); includes
  # [:alnum:] plus the combining diacritics used in author names
  "([] [().&;,\u2019'[:alnum:]\u0301 \u0300 \u0308 \u0306 \u030c ",
  "\u0327 \u0326 \u0303 \u030a \u0302 -]+)?$"
)

# Per-field validation regexes: a name fails to parse if any part does not fit
.ts_valid_genus_sign <- "^[\u00d7xX]?$"
.ts_valid_genus <- "^[A-Z][a-z\u00eb-]+$"
.ts_valid_species_sign <- "^[\u00d7xX]?$"
.ts_valid_epithet <- "^[a-z\ufb02-][a-z\ufb02-]+$"
.ts_valid_rank <- "^([a-z]+\\.?|\\[infrasp\\.unranked\\])?$"
.ts_valid_infra_epithet <- "^([a-z\ufb02-][a-z\ufb02_-]+)?$"

# Open-nomenclature qualifier tokens (an opt-in extension, via
# `strip_qualifiers`). Matches whole tokens only, via
# zero-width lookaround on surrounding whitespace/string boundaries, so
# words that merely contain these substrings (e.g. "affine") are untouched.
# `cf.`/`aff.` are open nomenclature (ON) qualifiers as reviewed by Sigovini,
# Keppel & Tagliapietra (2016) <doi:10.1111/2041-210X.12594>; `s.l.`/`s.str.`
# (sensu lato/stricto) are a separate, older circumscription convention (not
# part of that ON review) included here as a taxastand extension.
.ts_qualifier_re <- paste0(
  "(?<=\\s|^)(",
  "cf\\.?|",
  "aff\\.?|",
  "sensu stricto|",
  "sensu lato|",
  "s\\.str\\.?|",
  "s\\.l\\.?",
  ")(?=\\s|$)"
)

# The letters with diacritics that .ts_depunct() flattens: for each plain
# letter, the accented letters that become it. Covers Latin-1, Latin
# Extended-A and every other letter found in the standard forms of the 65,409
# IPNI author names (2026-11), so author names compare without their accents.
# A letter that is not here is deleted by .ts_depunct(), not flattened.
.ts_diacritic_letters <- c(
  a = paste0(
    "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u0101\u0103\u0105\u01ce",
    "\u1ea7\u00c0\u00c1\u00c2\u00c3\u00c4\u00c5\u0100\u0102\u0104"
  ),
  c = "\u00e7\u0107\u0109\u010b\u010d\u00c7\u0106\u0108\u010a\u010c",
  d = "\u00f0\u010f\u0111\u00d0\u010e\u0110",
  e = paste0(
    "\u00e8\u00e9\u00ea\u00eb\u0113\u0115\u0117\u0119\u011b\u1ec5",
    "\u00c8\u00c9\u00ca\u00cb\u0112\u0114\u0116\u0118\u011a"
  ),
  g = "\u011d\u011f\u0121\u0123\u011c\u011e\u0120\u0122",
  h = "\u0125\u0127\u0124\u0126",
  i = paste0(
    "\u00ec\u00ed\u00ee\u00ef\u0129\u012b\u012d\u012f\u0131\u0268",
    "\u00cc\u00cd\u00ce\u00cf\u0128\u012a\u012c\u012e\u0130"
  ),
  j = "\u0135\u0134",
  k = "\u0137\u0136",
  l = "\u013a\u013c\u013e\u0140\u0142\u0139\u013b\u013d\u013f\u0141",
  n = "\u00f1\u0144\u0146\u0148\u00d1\u0143\u0145\u0147",
  o = paste0(
    "\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u014d\u014f\u0151\u01d1",
    "\u00d2\u00d3\u00d4\u00d5\u00d6\u00d8\u014c\u014e\u0150\u043e"
  ),
  r = "\u0155\u0157\u0159\u0154\u0156\u0158",
  s = "\u015b\u015d\u015f\u0161\u0219\u015a\u015c\u015e\u0160\u0218\u0421",
  t = "\u0163\u0165\u0167\u021b\u0162\u0164\u0166\u021a",
  u = paste0(
    "\u00f9\u00fa\u00fb\u00fc\u0169\u016b\u016d\u016f\u0171\u0173",
    "\u00d9\u00da\u00db\u00dc\u0168\u016a\u016c\u016e\u0170\u0172"
  ),
  w = "\u0175\u0174",
  y = "\u00fd\u00ff\u0177\u00dd\u0176\u0178",
  z = "\u017a\u017c\u017e\u0179\u017b\u017d"
)

# Letters that become two letters (not a one-for-one swap)
.ts_diacritic_ligatures <- c(
  "\u00e6" = "ae", "\u00c6" = "ae", "\u0153" = "oe", "\u0152" = "oe",
  "\u00df" = "ss", "\u00fe" = "th", "\u00de" = "th",
  "\u0133" = "ij", "\u0132" = "ij"
)

# The one-for-one swaps as a pair of strings for chartr()
.ts_diacritics <- list(
  from = paste(.ts_diacritic_letters, collapse = ""),
  to = paste(
    strrep(names(.ts_diacritic_letters), nchar(.ts_diacritic_letters)),
    collapse = ""
  )
)

#' Remove punctuation and flatten diacritics
#'
#' Used by name parsing and matching. Vectorised over `x`.
#'
#' @param x Character vector.
#' @return Character vector, depunctuated and lower-cased.
#' @keywords internal
#' @noRd
.ts_depunct <- function(x) {
  # Diacritic flattening (precomposed Latin-1 / Latin Extended letters). Almost
  # all names are pure ASCII, so only run these passes on the (few) elements
  # that contain non-ASCII characters.
  nonascii <- which(nchar(x, type = "bytes") != nchar(x, type = "chars"))
  if (length(nonascii)) {
    y <- chartr(.ts_diacritics$from, .ts_diacritics$to, x[nonascii])
    for (i in seq_along(.ts_diacritic_ligatures)) {
      y <- gsub(
        names(.ts_diacritic_ligatures)[i], .ts_diacritic_ligatures[[i]], y,
        fixed = TRUE
      )
    }
    x[nonascii] <- y
  }

  # ' and ' / ' et ' (also ' et. ') to ' & '
  x <- gsub(" (and|et)\\.? ", " \\& ", x, perl = TRUE)

  # Keep only letters, digits, &, and the hybrid sign (parentheses and every
  # other character go); then lower-case
  x <- gsub("[^A-Za-z0-9&\u00d7]", "", x, perl = TRUE)
  tolower(x)
}

#' Parse taxonomic names
#'
#' Takes a character vector of names and returns a data frame with one row per
#' name and the seven parts as character columns: genus hybrid sign, genus,
#' species hybrid sign, specific epithet, infraspecific rank, infraspecific
#' epithet and author. A part that is absent is `NA`. Names that
#' fail validation have all parts `NA`.
#'
#' @param names Character vector of names.
#' @param strip_qualifiers Logical; if `TRUE`, remove standalone
#' open-nomenclature qualifier tokens (`cf.`, `aff.`, `s.l.`/`sensu lato`,
#' `s.str.`/`sensu stricto`) before parsing. On by default.
#' @return Data frame with the columns in `.ts_name_parts`.
#' @keywords internal
#' @noRd
.ts_parse_name_strings <- function(names, strip_qualifiers = TRUE) {
  name <- enc2utf8(names)

  # Optional taxastand extension: strip open-nomenclature qualifiers before
  # the whitespace clean-up below removes the double space left behind.
  if (isTRUE(strip_qualifiers)) {
    name <- gsub(.ts_qualifier_re, "", name, perl = TRUE)
  }

  # A slash separates people in an author string ("Smith/Jones"): make it a
  # space, before the whitespace clean-up below (deleting it would fuse the
  # two authors)
  name <- gsub("/", " ", name, fixed = TRUE)

  # Collapse and trim spaces, and write "ssp." as "subsp."
  name <- gsub(" {2,}", " ", name, perl = TRUE)
  name <- gsub("( +$|^ +)", "", name, perl = TRUE)
  name <- gsub(" ssp. ", " subsp. ", name, fixed = TRUE)

  # Clean characters that cannot be part of a name: an inverted question mark
  # and double quotes are removed, a non-breaking space becomes a space and an
  # em dash a hyphen
  name <- gsub("[\u00bf\"]", "", name, perl = TRUE) # remove \u00bf and "
  name <- gsub("\u00a0", " ", name, fixed = TRUE) # non-breaking space -> space
  name <- gsub("\u2014", "-", name, fixed = TRUE) # em dash -> hyphen

  # The big anchored parse regex.
  # The seven capture groups are the parts of the name; a group that did not
  # take part in the match, or a name that did not match, gives "".
  m <- regexpr(.ts_parse_re, name, perl = TRUE)
  start <- attr(m, "capture.start")
  len <- attr(m, "capture.length")
  parts <- lapply(seq_len(7L), function(i) {
    ifelse(
      start[, i] < 1L, "", substr(name, start[, i], start[, i] + len[, i] - 1L)
    )
  })
  matched <- m > 0L

  # Fix-ups: spaces before a separator are dropped, and a
  # lone x is the hybrid sign
  parts[1:6] <- lapply(parts[1:6], function(x) {
    x <- sub(" +$", "", x, perl = TRUE)
    x[x %in% c("x", "X")] <- "\u00d7"
    x
  })

  fail <- .ts_parse_failed(parts, name, matched)

  # A failed name has all parts empty
  parsed <- lapply(parts, function(x) {
    x[fail | x == ""] <- NA_character_
    x
  })
  names(parsed) <- .ts_name_parts
  as.data.frame(parsed, stringsAsFactors = FALSE)
}

# Validation. A name fails if it did not match, any
# field regex fails, or the depuncted re-made string differs from the input.
# `parts` is a list of the seven fields as character vectors ("" if empty).
.ts_parse_failed <- function(parts, name, matched) {
  remade <- do.call(paste, c(parts, sep = " "))
  remade <- gsub(" {2,}", " ", remade, perl = TRUE)
  remade <- gsub("(^ | $)", "", remade, perl = TRUE)

  depunct_eq <-
    gsub("\u00d7", "x", .ts_depunct(remade), fixed = TRUE) ==
      gsub("\u00d7", "x", .ts_depunct(name), fixed = TRUE)

  # A particle alone ("Foo bar de") is not an author
  only_particles <- grepl(
    paste0("^", .ts_particle_chain, "$"), parts[[7]],
    perl = TRUE
  )

  !matched |
    only_particles |
    !grepl(.ts_valid_genus_sign, parts[[1]], perl = TRUE) |
    !grepl(.ts_valid_genus, parts[[2]], perl = TRUE) |
    !grepl(.ts_valid_species_sign, parts[[3]], perl = TRUE) |
    !grepl(.ts_valid_epithet, parts[[4]], perl = TRUE) |
    !grepl(.ts_valid_rank, parts[[5]], perl = TRUE) |
    !grepl(.ts_valid_infra_epithet, parts[[6]], perl = TRUE) |
    !depunct_eq
}

# ---- R/prepared_reference.R
#' Prepare a reference for repeated matching
#'
#' Matching names against a reference spends most of its time preparing the
#' reference: finding the genus of every name, parsing the names and building
#' the keys used for comparison. `ts_optimize_ref()` does the first of
#' these once, and the other two lazily, one genus at a time, the first time a
#' query needs that genus. Pass the result to \code{\link{ts_match_names}()}
#' or \code{\link{ts_resolve_names}()} in place of the reference; repeated
#' calls (for example many batches of queries, or an interactive session
#' against a large reference such as WFO or GBIF) then skip work that has
#' already been done.
#'
#' Results are identical to those obtained by passing the reference directly.
#' The object holds the parsed names of every genus used so far, so it grows
#' with use, up to the size of the whole parsed reference.
#'
#' @param ref Character vector of reference names (with authors), or a
#'   dataframe of taxonomic data in Darwin Core format (see
#'   \code{\link{ts_resolve_names}()}). A dataframe can be used for both
#'   \code{\link{ts_match_names}()} and \code{\link{ts_resolve_names}()} (as
#'   `ref`); a character vector only for the former.
#' @param strip_qualifiers Logical; remove standalone open-nomenclature
#'   qualifiers (`cf.`, `aff.`, ...) from the reference names before parsing.
#'   See \code{\link{ts_parse_names}()}. Default: `TRUE`. The setting used
#'   here applies to the reference; the `strip_qualifiers` argument of the
#'   matching functions then applies to the query only.
#' @return A `ts_reference` object.
#' @export
#' @examples
#' data(filmy_taxonomy)
#' ref <- ts_optimize_ref(filmy_taxonomy)
#' ref
#' # Reuse for several calls
#' ts_match_names("Gonocormus minutum", ref, simple = TRUE)
#' ts_resolve_names("Gonocormus minutum", ref)
ts_optimize_ref <- function(ref, strip_qualifiers = TRUE) {
  assertthat::assert_that(assertthat::is.flag(strip_qualifiers))
  taxonomy <- NULL
  if (inherits(ref, "data.frame")) {
    assertthat::assert_that(
      "scientificName" %in% colnames(ref),
      msg = "ref must have a `scientificName` column"
    )
    cols <- intersect(
      c("taxonID", "acceptedNameUsageID", "taxonomicStatus", "scientificName"),
      colnames(ref)
    )
    taxonomy <- as.data.frame(ref)[, cols, drop = FALSE]
    ref <- unique(as.character(ref$scientificName))
  }
  assertthat::assert_that(
    is.character(ref),
    msg = "ref must be a character vector or data.frame"
  )
  assertthat::assert_that(
    !anyNA(ref),
    msg = "ref must not contain missing values"
  )
  .ts_new_reference(ref, strip_qualifiers, taxonomy)
}

#' @export
print.ts_reference <- function(x, ...) {
  cat(
    "<ts_reference>", length(x$names), "names in", length(x$genera),
    "genera\n"
  )
  cat("  genera parsed so far:", length(x$state$loaded), "\n")
  invisible(x)
}

# ---- Internals ------------------------------------------------------------
#
# A prepared reference keeps its raw names and the genus key of each, plus a
# mutable `state` environment holding a pool of every record parsed so far.
# The pool is append-only: genera that no query has needed yet are parsed in one
# batch and appended, so a call only has to select the rows of the genera it
# uses (by index) and never has to combine per-genus pieces.
#   loaded                genus keys already in the pool
#   row                   position of each pool record in the reference
#   genus_key             genus key of each pool record
#   id, genus, fields,  as returned by .ts_record_keys(), concatenated over
#   no_auth, auct         the batches
#   batches               one .ts_record_keys() object per batch, whose lazy
#                         key(method) fills `keys` (the pool-wide key vectors,
#                         extended batch by batch as they are asked for)
.ts_new_reference <- function(
  names, strip_qualifiers = TRUE,
  taxonomy = NULL
) {
  genus_key <- .ts_raw_genus_key(names)
  # nolint start: object_usage_linter.
  empty <- .ts_record_keys(.ts_empty_parsed_df())
  # nolint end
  state <- new.env(parent = emptyenv())
  state$loaded <- character()
  state$row <- integer()
  state$genus_key <- character()
  state$id <- empty$id
  state$genus <- empty$genus
  state$fields <- empty$fields
  state$no_auth <- empty$no_auth
  state$auct <- empty$auct
  state$batches <- list()
  state$keys <- list()
  state$keys_upto <- list()
  structure(
    list(
      names = names,
      genus_key = genus_key,
      genera = unique(genus_key),
      strip_qualifiers = strip_qualifiers,
      taxonomy = taxonomy,
      state = state
    ),
    class = "ts_reference"
  )
}

# Make sure the genera `keys` are in the pool. All genera that are not there yet
# are parsed together and appended as one batch.
.ts_ref_fill <- function(ref, keys) {
  st <- ref$state
  cold <- setdiff(keys, st$loaded)
  if (!length(cold)) {
    return(invisible())
  }
  rows <- which(ref$genus_key %in% cold)
  parsed <- tryCatch(
    ts_parse_names(
      ref$names[rows],
      strip_qualifiers = ref$strip_qualifiers,
      exclude_placeholders = FALSE
    ),
    error = function(e) {
      # Only error when none of the names could be parsed
      if (!grepl("No names could", conditionMessage(e), fixed = TRUE)) {
        stop(e)
      }
      .ts_empty_parsed_df()
    }
  )
  # Names that could not be parsed are dropped (with a warning); map the rest
  # back to their position in the reference. The ID encodes that position.
  rows <- rows[match(parsed$name, ref$names[rows])]
  parsed$id <- sprintf("ref-%d", rows)
  # nolint start: object_usage_linter.
  batch <- .ts_record_keys(parsed)
  # nolint end
  st$loaded <- c(st$loaded, cold)
  st$row <- c(st$row, rows)
  st$genus_key <- c(st$genus_key, ref$genus_key[rows])
  st$id <- c(st$id, batch$id)
  st$genus <- c(st$genus, batch$genus)
  st$fields <- Map(c, st$fields, batch$fields)
  st$no_auth <- c(st$no_auth, batch$no_auth)
  st$auct <- c(st$auct, batch$auct)
  st$batches[[length(st$batches) + 1L]] <- batch
  invisible()
}

# Comparison key `method` for every record in the pool, built for the batches
# added since it was last asked for
.ts_pool_key <- function(st, method) {
  done <- if (is.null(st$keys_upto[[method]])) 0L else st$keys_upto[[method]]
  n <- length(st$batches)
  if (done < n) {
    new <- unlist(
      lapply(st$batches[(done + 1L):n], function(b) b$key(method)),
      use.names = FALSE
    )
    st$keys[[method]] <- c(st$keys[[method]], new)
    st$keys_upto[[method]] <- n
  }
  st$keys[[method]]
}

# The part of the reference that could match the query (see R/genus_filter.R),
# in original reference order: the IDs and names of the records, and their
# match keys in the form the matcher reads
.ts_ref_subset <- function(ref, query_parsed_df, max_dist_genus) {
  keep_keys <- .ts_genus_keep_keys(query_parsed_df, ref$genera, max_dist_genus)
  .ts_ref_fill(ref, keep_keys[keep_keys %in% ref$genera])
  st <- ref$state
  sel <- which(st$genus_key %in% keep_keys)
  sel <- sel[order(st$row[sel])]
  cache <- new.env(parent = emptyenv())
  keys <- list(
    id = st$id[sel],
    genus = st$genus[sel],
    fields = lapply(st$fields, function(x) x[sel]),
    no_auth = st$no_auth[sel],
    auct = st$auct[sel],
    key = function(method) {
      if (is.null(cache[[method]])) {
        assign(method, .ts_pool_key(st, method)[sel], envir = cache)
      }
      cache[[method]]
    }
  )
  list(ids = keys$id, names = ref$names[st$row[sel]], keys = keys)
}

# ---- R/ts_cache.R
#' Show or clear the files downloaded by ts_load_ref()
#'
#' `ts_show_ref_cache()` lists the files that \code{\link{ts_load_ref}()} has
#' downloaded; `ts_clear_ref_cache()` deletes them. Neither uses the internet.
#'
#' The folder is `cache_dir` if given, otherwise the folder in the option
#' `taxastand.cache_dir` if set, otherwise a folder in [tempdir()] (removed when
#' R closes). Only files made by `ts_load_ref()` (names like
#' `1a2b3c4d-name.zip`, and `.part` files left by a failed download) are
#' listed or deleted; other files in the folder are never touched. The index
#' file that lets a downloaded named source be used without the internet (see
#' \code{\link{ts_load_ref}()}) is removed with the last file it refers to.
#'
#' @param cache_dir Character; the folder to look in. Default `NULL`.
#' @param older_than Numeric; only delete files last modified more than this
#'   many days ago. Default `NULL` (delete all).
#' @param ask Logical; ask before deleting? Default `TRUE` in an interactive
#'   session. There is never a prompt when not interactive.
#'
#' @return `ts_show_ref_cache()` returns a dataframe with one row per file: the
#'   original `file` name, `size` (such as "121.7 MB"), `modified` and `path`.
#'   It is empty if there is nothing in the folder. `ts_clear_ref_cache()`
#'   invisibly returns the paths of the deleted files.
#' @export
#' @examples
#' ts_show_ref_cache()
#' ts_clear_ref_cache()
ts_show_ref_cache <- function(cache_dir = NULL) {
  assertthat::assert_that(
    is.null(cache_dir) || assertthat::is.string(cache_dir)
  )
  dir <- .ts_cache_path(cache_dir)
  paths <- .ts_cache_files(dir)
  info <- file.info(paths)
  out <- data.frame(
    file = sub("^[0-9a-f]{8}-", "", basename(paths)),
    size = .ts_size(info$size),
    modified = info$mtime,
    path = paths,
    stringsAsFactors = FALSE
  )
  out <- out[order(out$file), , drop = FALSE]
  rownames(out) <- NULL
  if (nrow(out) == 0) {
    .ts_inform("No downloaded files in ", dir)
  } else {
    .ts_inform("Downloaded files in ", dir)
  }
  out
}

#' @rdname ts_show_ref_cache
#' @export
ts_clear_ref_cache <- function(cache_dir = NULL, older_than = NULL,
                               ask = interactive()) {
  assertthat::assert_that(
    is.null(cache_dir) || assertthat::is.string(cache_dir),
    is.null(older_than) ||
      (is.numeric(older_than) && length(older_than) == 1 && !is.na(older_than)),
    assertthat::is.flag(ask), !is.na(ask)
  )
  dir <- .ts_cache_path(cache_dir)
  paths <- .ts_cache_files(dir)
  if (!is.null(older_than)) {
    age <- as.numeric(difftime(Sys.time(), file.info(paths)$mtime,
      units = "days"
    ))
    paths <- paths[age > older_than]
  }
  if (length(paths) == 0) {
    .ts_inform("Nothing to delete in ", dir)
    return(invisible(character(0)))
  }
  size <- .ts_size(sum(file.size(paths)))
  if (ask) {
    ok <- utils::askYesNo(
      paste0("Delete ", length(paths), " file(s) (", size, ") in ", dir, "?"),
      default = FALSE
    )
    if (!isTRUE(ok)) {
      .ts_inform("Nothing deleted.")
      return(invisible(character(0)))
    }
  }
  done <- paths[file.remove(paths)]
  .ts_index_prune(cache_dir)
  .ts_inform("Deleted ", length(done), " file(s), freeing ", size, ".")
  invisible(done)
}

# Files in `dir` that ts_load_ref() made: "<8 hex>-<name>" and "*.part"
.ts_cache_files <- function(dir) {
  if (!dir.exists(dir)) {
    return(character(0))
  }
  f <- list.files(dir, full.names = TRUE)
  f <- f[!dir.exists(f)]
  f[grepl("^[0-9a-f]{8}-.", basename(f)) | grepl("\\.part$", basename(f))]
}

# The cache index ------------------------------------------------------------

# A named source is found from its version by asking the internet (for example
# the Zenodo record of a WFO version). So that a download can be used without
# the internet, each download of a named source is recorded in a small file in
# the cache folder: one row per download, with the source, the version, the URL,
# and the upstream version if the source has one. A row is only used if its file
# is still in the cache.
.ts_index_path <- function(cache_dir = NULL) {
  file.path(.ts_cache_path(cache_dir), "taxastand-index.csv")
}

.ts_index_read <- function(cache_dir = NULL) {
  path <- .ts_index_path(cache_dir)
  cols <- c("source", "version", "url", "upstream_version")
  empty <- stats::setNames(
    data.frame(character(), character(), character(), character()), cols
  )
  if (!file.exists(path)) {
    return(empty)
  }
  idx <- tryCatch(
    utils::read.csv(path, colClasses = "character", na.strings = "NA"),
    error = function(e) NULL
  )
  if (is.null(idx) || !all(cols %in% colnames(idx))) {
    return(empty) # unreadable: treat as empty
  }
  idx[, cols, drop = FALSE]
}

# Record a download (replacing an earlier row for the same source and version)
.ts_index_add <- function(cache_dir, source, version, url,
                          upstream_version = NULL) {
  idx <- .ts_index_read(cache_dir)
  idx <- idx[!(idx$source == source & idx$version == version), , drop = FALSE]
  idx[nrow(idx) + 1, ] <- c(
    source, version, url,
    if (is.null(upstream_version)) NA_character_ else upstream_version
  )
  # a failure to write the index only means the next call uses the internet
  try(
    utils::write.csv(idx, .ts_index_path(cache_dir), row.names = FALSE),
    silent = TRUE
  )
  invisible(idx)
}

# The recorded download of `source`: the one for `version`, or the newest if
# `version` is NULL. NULL if there is none whose file is still in the cache.
# Returns what a source's resolve() function returns.
.ts_index_find <- function(cache_dir, source, version) {
  idx <- .ts_index_read(cache_dir)
  idx <- idx[idx$source == source, , drop = FALSE]
  # nolint start: object_usage_linter.
  in_cache <- file.exists(vapply(
    idx$url, .ts_cache_file, "", cache_dir = cache_dir
  ))
  # nolint end
  idx <- idx[in_cache, , drop = FALSE]
  if (!is.null(version)) {
    idx <- idx[idx$version == version, , drop = FALSE]
  }
  if (nrow(idx) == 0) {
    return(NULL)
  }
  v <- numeric_version(sub("^v", "", idx$version), strict = FALSE)
  row <- idx[order(v, idx$version, decreasing = TRUE)[1], ]
  extra <- list()
  if (!is.na(row$upstream_version)) {
    extra$upstream_version <- row$upstream_version
  }
  list(version = row$version, url = row$url, extra = extra)
}

# Remove the rows of files that are no longer in the cache, and the index
# itself if nothing is left
.ts_index_prune <- function(cache_dir = NULL) {
  path <- .ts_index_path(cache_dir)
  if (!file.exists(path)) {
    return(invisible())
  }
  idx <- .ts_index_read(cache_dir)
  # nolint start: object_usage_linter.
  keep <- file.exists(vapply(
    idx$url, .ts_cache_file, "", cache_dir = cache_dir
  ))
  # nolint end
  if (!any(keep)) {
    unlink(path)
  } else if (!all(keep)) {
    utils::write.csv(idx[keep, , drop = FALSE], path, row.names = FALSE)
  }
  invisible()
}

# Human-readable file sizes, such as "121.7 MB"
.ts_size <- function(bytes) {
  vapply(
    bytes,
    function(b) {
      format(structure(b, class = "object_size"),
        units = "auto",
        standard = "SI"
      )
    },
    character(1)
  )
}

# ---- R/ts_format_ref.R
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

# ---- R/ts_load_ref.R
#' Load a reference from a named source, a URL or a file
#'
#' Gets a table of taxonomic names in Darwin Core format, by downloading it
#' (from a named source or a URL) or reading it from a local file, optionally
#' keeps only some taxa, and formats it with \code{\link{ts_format_ref}()}. The
#' result can be used directly as `ref` in \code{\link{ts_match_names}()} and
#' \code{\link{ts_resolve_names}()}, or passed to
#' \code{\link{ts_optimize_ref}()}.
#'
#' Give the data in one of three ways, and only one:
#'
#' - `source`: the name of a source that taxastand knows how to download, such
#'   as `"wfo"` (World Flora Online) or `"itis"` (the Integrated Taxonomic
#'   Information System). See \code{\link{ts_show_ref_sources}()} for the
#'   list, licenses and how to cite them. The latest version is used unless you
#'   give a `version`, and the version that was used is recorded in the result.
#' - `url`: a direct link (HTTPS) to a file, not to a web page about it.
#' - `file`: the path to a file on your computer.
#'
#' A file can be a comma- or tab-separated text file (such as `.csv`, `.tsv` or
#' `.txt`, also compressed as `.gz`), a zipped Darwin Core Archive (`.zip`), or
#' a Parquet file (which needs the nanoparquet or the duckdb package; `"itis"`,
#' `"col"`, `"gbif"`, `"ncbi"`, `"ott"`, `"fb"` and `"slb"` are Parquet files
#' of the [taxadb](https://docs.ropensci.org/taxadb/) snapshots).
#' Those seven sources are downloaded from data.source.coop, a site that
#' taxastand does not control; if it is down, `"wfo"`, `"ppg"`, `url` and
#' `file` still work (a Parquet file can be downloaded by hand and given as
#' `file`).
#' The NCBI Taxonomy (`"ncbi"`) is filtered: only scientific names and their
#' synonyms are kept, and common names, acronyms, BLAST names, type material
#' and the "authority" entries (which repeat a name with its author) are
#' removed. For unfiltered NCBI data, obtain it yourself and give it as `file`
#' (or `url`), which are not filtered.
#' The type is found from the contents of the file, not its name. For a Darwin
#' Core Archive, the file with the taxa (the "core") and its columns are found
#' from the `meta.xml` file in the archive. All columns are read as text.
#'
#' Steps:
#'
#' 1. The file is downloaded (for `source` and `url`). It is saved to a
#'    temporary file first and moved into place only when complete, so an
#'    interrupted download leaves nothing behind.
#' 2. The file is read.
#' 3. If `taxon` is given, \code{\link{ts_subset_ref}()} keeps only those taxa
#'    and their synonyms.
#' 4. The table is formatted with \code{\link{ts_format_ref}()}.
#'
#' Nothing is downloaded or written unless this function is called. Downloads
#' are kept in a folder for reuse: `cache_dir` if given, otherwise the folder
#' in the option `taxastand.cache_dir` if set, otherwise a folder in
#' [tempdir()], which is removed when R closes. To keep downloads between R
#' sessions, give a `cache_dir` (or set the option). If the file is already
#' there, it is used and not downloaded again, unless `refresh = TRUE`.
#'
#' A named `source` also works without the internet once it is in the cache. A
#' download is recorded in a small index file in the cache folder, so a
#' `version` that was downloaded before is loaded without any request. With no
#' `version` (the latest), the internet is asked first so that new versions
#' are found; if it cannot be reached, the newest cached version is used, and a
#' message says which. A `source` that is not in the cache needs the internet,
#' and so does `refresh = TRUE`. See
#' \code{\link{ts_show_ref_cache}()} and \code{\link{ts_clear_ref_cache}()} to
#' check and free the space. To silence the messages, set
#' `options(taxastand.verbosity = "quiet")` (see
#' \code{\link{taxastand-package}}).
#' Downloads from named sources can be large (World Flora Online is about
#' 120 MB, and GBIF about 360 MB), so loading can take a few minutes. Large
#' tables also need a lot of memory (a few GB for GBIF). For Parquet files, if
#' the duckdb package is installed and `taxon` is given, only the rows for
#' `taxon` and their synonyms are read, which is much faster and needs much less
#' memory; the result is the same.
#'
#' Checking that the data are what you expect is up to you: the
#' [dwctaxon](https://docs.ropensci.org/dwctaxon/) package can validate Darwin
#' Core taxonomic data. Check the license of the data before reusing it.
#'
#' @param source Character; name of a source to download (see Details and
#'   \code{\link{ts_show_ref_sources}()}).
#' @param url Character; HTTPS URL of a file. It must be a direct link to the
#'   file itself, not to a web page about it. Links that redirect to the file
#'   are fine.
#' @param file Character; path to a file.
#' @param version Optional character. For `source`, the version to download,
#'   such as `"2026-06"` for `"wfo"` (versions from `"2022-12"` on) or
#'   `"v2.1.0"` for `"ppg"`; the default is the latest version (see
#'   `ts_show_ref_sources(versions = TRUE)` for the versions you can use). For
#'   `url` and `file`, a label for the version of the data, which is only
#'   stored in the `ts_source` attribute of the result so the reference can be
#'   cited.
#' @param cache_dir Character; folder in which to keep downloaded files. Default
#'   `NULL` (see Details).
#' @param taxon,rank Optional; keep only these taxa (and their synonyms), as in
#'   \code{\link{ts_subset_ref}()}.
#' @param col_map,drop_ranks Passed to \code{\link{ts_subset_ref}()} (`col_map`)
#'   and \code{\link{ts_format_ref}()} (both). Not needed for named sources.
#' @param keep_cols Passed to \code{\link{ts_format_ref}()}: names of other
#'   columns to keep, such as `"nomenclaturalStatus"`. For named sources that
#'   only read some columns of the file (such as `"wfo"`), these are read too.
#' @param refresh Logical; download again even if the file is already in
#'   `cache_dir`? Default `FALSE`.
#' @param strip_year Passed to \code{\link{ts_format_ref}()}: remove a year at
#'   the end of a name or author (as in NCBI's `"C.Presl, 1836"`)? Default
#'   `TRUE`.
#'
#' @return A dataframe as returned by \code{\link{ts_format_ref}()}, with the
#'   `ts_source` attribute describing where the data came from (the source,
#'   URL or file, version, license and citation if known, and the date it was
#'   read).
#' @export
#' @examples
#' # Read a reference from a file, with no download
#' f <- tempfile(fileext = ".csv")
#' write.csv(
#'   data.frame(
#'     taxonID = c("1", "2"), acceptedNameUsageID = c("1", "1"),
#'     taxonomicStatus = c("accepted", "synonym"),
#'     scientificName = c(
#'       "Polypodium vulgare L.", "Polypodium rotundatum Willd."
#'     )
#'   ),
#'   f,
#'   row.names = FALSE
#' )
#' ts_load_ref(file = f, version = "example")
#'
#' @examplesIf interactive()
#' # Download a named source, which needs internet, and keep only one family.
#' # The file goes to a temporary folder unless you give `cache_dir`, where it
#' # is kept so it is not downloaded again next time.
#' ref <- ts_load_ref(source = "wfo", taxon = "Polypodiaceae")
#'
#' # A direct HTTPS link to a file works too, with the `url` argument
#' ref <- ts_load_ref(
#'   url = paste0(
#'     "https://raw.githubusercontent.com/pteridogroup/ppg/v2.1.0/",
#'     "data/ppg.csv"
#'   ),
#'   taxon = "Polypodiaceae"
#' )
ts_load_ref <- function(source = NULL, url = NULL, file = NULL, version = NULL,
                        cache_dir = NULL, taxon = NULL, rank = NULL,
                        col_map = NULL,
                        drop_ranks = ts_ranks_above_species(),
                        keep_cols = NULL,
                        refresh = FALSE,
                        strip_year = TRUE) {
  .ts_check_load_args(source, url, file, version, cache_dir, refresh)

  info <- list()
  keep <- NULL
  drop_status <- NULL
  if (!is.null(source)) {
    spec <- .ts_load_source(source, version, cache_dir, refresh)
    version <- spec$version
    url <- spec$url
    keep <- spec$keep
    drop_status <- spec$drop_status
    if (!is.null(keep)) keep <- union(keep, keep_cols)
    info <- spec$info
  }
  if (!is.null(url)) {
    path <- .ts_load_download(url, source, cache_dir, refresh)
    if (!is.null(source)) {
      # nolint start: object_usage_linter.
      .ts_index_add(cache_dir, source, version, url, info$upstream_version)
      # nolint end
    }
    info$url <- url
  } else {
    assertthat::assert_that(
      file.exists(file), !dir.exists(file),
      msg = paste0("`file` is not an existing file: ", file)
    )
    path <- file
    info$file <- file
  }
  info$version <- version
  info$retrieved <- as.character(Sys.Date())

  raw <- .ts_read_table(path, keep = keep, taxon = taxon, rank = rank)
  raw <- .ts_drop_status(raw, drop_status)

  if (!is.null(taxon)) {
    raw <- ts_subset_ref(raw, taxon, rank = rank, col_map = col_map)
  }

  out <- ts_format_ref(
    raw,
    col_map = col_map, drop_ranks = drop_ranks, keep_cols = keep_cols,
    source = info, strip_year = strip_year
  )
  .ts_load_report(out, info, source, url, file)
  out
}

# Validate the arguments of ts_load_ref()
.ts_check_load_args <- function(source, url, file, version, cache_dir,
                                refresh) {
  given <- c(
    source = !is.null(source), url = !is.null(url),
    file = !is.null(file)
  )
  assertthat::assert_that(
    sum(given) == 1,
    msg = "Give exactly one of `source`, `url` or `file`"
  )
  assertthat::assert_that(
    is.null(source) || assertthat::is.string(source),
    is.null(url) || assertthat::is.string(url),
    is.null(file) || assertthat::is.string(file),
    is.null(version) || assertthat::is.string(version),
    is.null(cache_dir) || assertthat::is.string(cache_dir),
    assertthat::is.flag(refresh), assertthat::noNA(refresh)
  )
}

# Look up a named source: the version and the URL to download, the columns to
# keep, and the information to record in the result (`info`).
#
# Finding the URL of a version needs the internet, except when the version was
# downloaded before (it is recorded in the cache index, see .ts_index_add()):
#   - an explicit `version` that is in the cache is used without asking the
#     internet (unless `refresh`)
#   - the latest version (`version = NULL`) is always looked up, so that new
#     versions are found; but if that fails, the newest cached version of the
#     source is used, with a message
.ts_load_source <- function(source, version, cache_dir = NULL,
                            refresh = FALSE) {
  srcs <- .ts_sources()
  assertthat::assert_that(
    source %in% names(srcs),
    msg = paste0(
      "Unknown `source` '", source, "'. Choose one of: ",
      toString(names(srcs)),
      " (see ts_show_ref_sources()), or use `url` or `file`."
    )
  )
  spec <- srcs[[source]]
  resolved <- NULL
  if (!is.null(version) && !refresh) {
    # nolint start: object_usage_linter.
    resolved <- .ts_index_find(cache_dir, source, version)
    # nolint end
  }
  if (is.null(resolved)) {
    if (is.null(version)) .ts_state$taxadb_manifests <- NULL # look for new ones
    resolved <- tryCatch(
      spec$resolve(version),
      error = function(e) {
        cached <- if (is.null(version) && !refresh) {
          # nolint start: object_usage_linter.
          .ts_index_find(cache_dir, source, NULL)
          # nolint end
        }
        if (is.null(cached)) stop(e)
        .ts_inform(
          "Could not look up the latest version of ", spec$name, " (",
          sub("\n.*$", "", conditionMessage(e)), "). Using the cached ",
          "version ", cached$version, "."
        )
        cached
      }
    )
  }
  list(
    version = resolved$version,
    url = resolved$url,
    keep = spec$keep,
    drop_status = spec$drop_status,
    info = c(
      list(
        source = source, name = spec$name, license = spec$license,
        citation = spec$citation
      ),
      resolved$extra
    )
  )
}

# Remove the rows whose taxonomicStatus is one of `status` (some sources have
# rows that are not scientific names; see .ts_ncbi_drop_status)
.ts_drop_status <- function(raw, status) {
  if (is.null(status) || !"taxonomicStatus" %in% colnames(raw)) {
    return(raw)
  }
  drop <- tolower(trimws(raw$taxonomicStatus)) %in% status
  raw[!drop, , drop = FALSE]
}

# Download (or find in the cache) the file at `url`; return its path
.ts_load_download <- function(url, source, cache_dir, refresh) {
  assertthat::assert_that(
    grepl("^https://", url),
    msg = "`url` must be an HTTPS URL (starting with 'https://')"
  )
  from_taxadb <- startsWith(url, .ts_taxadb_base)
  tryCatch(
    .ts_cached_download(
      url, cache_dir, refresh,
      advice = if (from_taxadb) "" else .ts_url_advice
    ),
    error = function(e) {
      if (from_taxadb) {
        stop(.ts_taxadb_error(
          "Could not download the taxadb snapshot from data.source.coop.",
          conditionMessage(e)
        ), call. = FALSE)
      }
      hint <- if (!is.null(source)) {
        paste0(
          "\nTo see the versions you can use, run ",
          "ts_show_ref_sources(versions = TRUE)."
        )
      }
      stop(conditionMessage(e), hint, call. = FALSE)
    }
  )
}

# Say what was loaded; the citation is given once per R session for each source
.ts_load_report <- function(out, info, source, url, file) {
  from <- if (!is.null(info$name)) {
    info$name
  } else if (!is.null(url)) {
    url
  } else {
    file
  }
  .ts_inform(
    "Loaded ", nrow(out), " names from ", from,
    if (!is.null(info$version)) paste0(" (version ", info$version, ")"),
    if (!is.null(info$license)) paste0(", license ", info$license), "."
  )
  if (!is.null(source) && !is.null(info$citation) && !.ts_quiet() &&
    !source %in% .ts_state$cited) {
    message("Please cite: ", info$citation)
    .ts_state$cited <- c(.ts_state$cited, source)
  }
}

# Folder used to keep downloads
.ts_cache_path <- function(cache_dir = NULL) {
  if (is.null(cache_dir)) cache_dir <- getOption("taxastand.cache_dir")
  if (is.null(cache_dir)) cache_dir <- file.path(tempdir(), "taxastand")
  path.expand(cache_dir)
}

# Same, but make sure the folder exists
.ts_cache_dir <- function(cache_dir = NULL) {
  cache_dir <- .ts_cache_path(cache_dir)
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE)
  }
  cache_dir
}

# Short, deterministic hash of a string: 8 hex digits, the same in every
# session (so a persistent cache is reused). Not cryptographic; it only has to
# keep files with the same name from different URLs apart.
.ts_url_hash <- function(x) {
  h <- 5381
  for (ch in utf8ToInt(x)) {
    # stays below 2^53, so the arithmetic is exact in doubles
    h <- (h * 33 + ch) %% 4294967291
  }
  sprintf("%04x%04x", h %/% 65536, h %% 65536)
}

# Where the download of `url` is kept in the cache. The hash keeps files with
# the same name from different URLs apart.
.ts_cache_file <- function(url, cache_dir = NULL) {
  name <- basename(sub("[?#].*$", "", url))
  if (!nzchar(name)) name <- "download"
  file.path(.ts_cache_path(cache_dir), paste0(.ts_url_hash(url), "-", name))
}

# What to tell the user when a download fails
.ts_url_advice <- "\nCheck your internet connection and the URL."

# Download `url` into the cache (unless it is already there); return the path
.ts_cached_download <- function(url, cache_dir, refresh,
                                advice = .ts_url_advice) {
  dir <- .ts_cache_dir(cache_dir)
  dest <- .ts_cache_file(url, cache_dir)
  if (file.exists(dest) && !refresh) {
    return(dest)
  }
  .ts_inform("Downloading ", url)
  tmp <- tempfile(tmpdir = dir, fileext = ".part")
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch(
    {
      .ts_fetch(url, tmp)
      file.exists(tmp) && file.size(tmp) > 0
    },
    error = function(e) {
      stop(
        "Could not download ", url, ": ", conditionMessage(e), advice,
        call. = FALSE
      )
    }
  )
  if (!isTRUE(ok)) {
    stop("Could not download ", url, ": the file is empty.", call. = FALSE)
  }
  if (!file.rename(tmp, dest)) {
    stop("Could not save the download to ", dest, call. = FALSE)
  }
  dest
}

# Download `url` to `dest` with base R. Warnings (for example, failure to
# connect or an HTTP error) are turned into errors. Kept separate so tests can
# replace it without using the internet.
.ts_fetch <- function(url, dest) {
  old <- options(timeout = max(3600, getOption("timeout")))
  on.exit(options(old), add = TRUE)
  withCallingHandlers(
    utils::download.file(url, dest, mode = "wb", quiet = TRUE),
    warning = function(w) stop(conditionMessage(w), call. = FALSE)
  )
  invisible(dest)
}

# Is the file a zip file? Zip files start with the bytes "PK" followed by 3, 4
# (or 5, 6 if the archive is empty).
.ts_is_zip <- function(path) {
  sig <- readBin(path, what = "raw", n = 4)
  length(sig) == 4 && sig[1] == as.raw(0x50) && sig[2] == as.raw(0x4b) &&
    sig[3] %in% as.raw(c(0x03, 0x05))
}

# Is the file a Parquet file? (they start with "PAR1")
.ts_is_parquet <- function(path) {
  identical(readBin(path, what = "raw", n = 4), charToRaw("PAR1"))
}

# Read a Parquet file as character columns (only the columns in `keep`, if
# given). With the duckdb package and a `taxon`, only the rows that
# ts_subset_ref() will keep are read (it is still run afterwards, so the result
# is the same); otherwise nanoparquet reads the whole file.
#
# Which reader is used:
#   - neither package installed: error
#   - duckdb and `taxon` given: duckdb, filtering while it reads (if it cannot
#     filter, e.g. the file has no columns for higher ranks, it gives NULL)
#   - nanoparquet installed: nanoparquet, which reads the whole file (also the
#     fallback when duckdb gave NULL)
#   - only duckdb installed: duckdb reads the whole file
.ts_read_parquet <- function(path, keep = NULL, taxon = NULL, rank = NULL) {
  have_np <- .ts_have_package("nanoparquet")
  have_duck <- .ts_have_package("duckdb") && .ts_have_package("DBI")
  if (!have_np && !have_duck) {
    stop(
      "Reading a Parquet file needs the nanoparquet or the duckdb package. ",
      "Install one with install.packages(\"nanoparquet\").",
      call. = FALSE
    )
  }
  x <- NULL
  if (have_duck && (!is.null(taxon) || !have_np)) {
    x <- .ts_read_parquet_duckdb(path, keep, taxon, rank)
  }
  if (is.null(x) && !have_np) {
    x <- .ts_read_parquet_duckdb(path, keep, NULL, NULL) # subset in R later
  }
  if (is.null(x)) {
    schema <- nanoparquet::read_parquet_schema(path)
    cols <- schema$name[!is.na(schema$type)] # the first row is the file itself
    if (!is.null(keep)) cols <- intersect(cols, keep)
    x <- as.data.frame(
      nanoparquet::read_parquet(path, col_select = cols),
      stringsAsFactors = FALSE
    )
  }
  x[] <- lapply(x, function(v) {
    if (is.character(v)) {
      v[!is.na(v) & !nzchar(v)] <- NA_character_
      v
    } else {
      as.character(v)
    }
  })
  x
}

# Read a Parquet file with duckdb. If `taxon` is given and the file has columns
# for higher ranks, only the rows matching ts_subset_ref() are read: rows with
# `taxon` in one of those columns, their synonyms, and the accepted names of
# those synonyms. Returns NULL if `taxon` is given but cannot be used this way
# (the caller then reads everything and ts_subset_ref() does the work).
.ts_read_parquet_duckdb <- function(path, keep, taxon, rank) {
  args <- list()
  # do not create a folder in the home directory
  if ("shared_home" %in% names(formals(duckdb::duckdb))) {
    args$shared_home <- FALSE
  }
  con <- DBI::dbConnect(do.call(duckdb::duckdb, args))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbExecute(con, paste0(
    "SET temp_directory = ", DBI::dbQuoteString(con, tempfile("duckdb")), ";"
  ))
  # duckdb otherwise keeps a lot of the file in memory (GBIF: 2.3 GB, 1 GB with
  # this limit, in about the same time)
  DBI::dbExecute(con, "SET memory_limit = '1GB';")
  src <- paste0("read_parquet(", DBI::dbQuoteString(con, path), ")")
  all_cols <- DBI::dbGetQuery(
    con, paste0("DESCRIBE SELECT * FROM ", src)
  )$column_name
  cols <- if (is.null(keep)) all_cols else intersect(all_cols, keep)
  q <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  select <- toString(q(cols))

  # nolint start: object_usage_linter.
  rank_cols <- intersect(.ts_subset_rank_columns(), all_cols)
  # nolint end
  if (!is.null(rank)) rank_cols <- intersect(rank_cols, tolower(trimws(rank)))
  use_filter <- !is.null(taxon) && length(rank_cols) > 0 &&
    all(c("taxonID", "acceptedNameUsageID") %in% all_cols)
  if (!is.null(taxon) && !use_filter) {
    return(NULL)
  }
  if (!use_filter) {
    return(DBI::dbGetQuery(con, paste0("SELECT ", select, " FROM ", src)))
  }

  taxa <- toString(DBI::dbQuoteString(con, unique(trimws(taxon))))
  hit_where <- paste(paste0(q(rank_cols), " IN (", taxa, ")"),
    collapse = " OR "
  )
  DBI::dbGetQuery(con, paste0(
    "WITH base AS (SELECT ", select, " FROM ", src, "), ",
    "hit AS (SELECT * FROM base WHERE ", hit_where, "), ",
    "kept AS (SELECT * FROM hit UNION SELECT * FROM base WHERE ",
    q("acceptedNameUsageID"), " IN (SELECT ", q("taxonID"), " FROM hit)) ",
    "SELECT * FROM kept UNION SELECT * FROM base WHERE ",
    q("taxonID"), " IN (SELECT ", q("acceptedNameUsageID"), " FROM kept)"
  ))
}

.ts_have_package <- function(pkg) requireNamespace(pkg, quietly = TRUE)

# Read a table from a text file or a Darwin Core Archive (zip) as character
.ts_read_table <- function(path, keep = NULL, taxon = NULL, rank = NULL) {
  if (.ts_is_parquet(path)) {
    return(.ts_read_parquet(path, keep, taxon, rank))
  }
  if (.ts_is_zip(path)) {
    dir <- tempfile("dwca")
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    tryCatch(
      utils::unzip(path, exdir = dir),
      error = function(e) stop("Could not unzip ", path, call. = FALSE),
      warning = function(w) stop("Could not unzip ", path, call. = FALSE)
    )
    return(.ts_read_dwca(dir, list.files(dir, recursive = TRUE), keep))
  }
  .ts_read_delim(path, keep = keep)
}

# Read a delimited text file as character; the delimiter is found from the first
# line unless given. If `keep` is given, only those columns are read (this saves
# a lot of memory for large files). In tab-separated files quotes are not
# interpreted, because some databases have stray quotes in free-text columns;
# quotes wrapped around a whole value are removed instead.
.ts_read_delim <- function(path, sep = NULL, header = TRUE, skip = 0,
                           keep = NULL) {
  first <- readLines(path, n = skip + 1, warn = FALSE, encoding = "UTF-8")
  first <- first[length(first)]
  if (is.null(sep)) {
    n_tab <- lengths(regmatches(first, gregexpr("\t", first, fixed = TRUE)))
    n_comma <- lengths(regmatches(first, gregexpr(",", first, fixed = TRUE)))
    sep <- if (length(first) && n_tab > n_comma) "\t" else ","
  }
  tab <- identical(sep, "\t")
  col_classes <- "character"
  if (!is.null(keep) && header && length(first)) {
    nm <- strsplit(first, sep, fixed = TRUE)[[1]]
    nm <- sub('^"(.*)"$', "\\1", nm)
    col_classes <- ifelse(nm %in% keep, "character", "NULL")
  }
  x <- utils::read.table(
    path,
    sep = sep, header = header, skip = skip,
    quote = if (tab) "" else "\"",
    colClasses = col_classes, na.strings = c("", "NA"),
    comment.char = "", fill = TRUE, check.names = FALSE,
    stringsAsFactors = FALSE, encoding = "UTF-8", strip.white = FALSE
  )
  if (tab) {
    # useBytes: some files have invalid UTF-8 in free-text columns
    x[] <- lapply(x, function(v) sub('^"(.*)"$', "\\1", v, useBytes = TRUE))
  }
  x
}

# Read the core table of an unzipped Darwin Core Archive. The files and columns
# come from meta.xml if there is one; otherwise the archive must hold a single
# table with a header.
.ts_read_dwca <- function(dir, files, keep = NULL) {
  meta <- files[tolower(basename(files)) == "meta.xml"]
  if (length(meta) == 0) {
    tables <- files[grepl("\\.(csv|tsv|txt)$", files, ignore.case = TRUE)]
    if (length(tables) != 1) {
      stop(
        "The zip file has no meta.xml, and does not hold exactly one table",
        call. = FALSE
      )
    }
    return(.ts_read_delim(file.path(dir, tables), keep = keep))
  }
  xml <- paste(readLines(file.path(dir, meta[1]), warn = FALSE), collapse = " ")
  core <- regmatches(xml, regexpr("<core\\b.*?</core>", xml, perl = TRUE))
  assertthat::assert_that(
    length(core) == 1,
    msg = "meta.xml in the zip file has no core table"
  )
  core_tag <- regmatches(core, regexpr("<core\\b[^>]*>", core))
  sep <- .ts_xml_attr(core_tag, "fieldsTerminatedBy")
  sep <- if (is.na(sep)) "," else gsub("\\t", "\t", sep, fixed = TRUE)
  skip <- suppressWarnings(
    as.integer(.ts_xml_attr(core_tag, "ignoreHeaderLines"))
  )
  if (is.na(skip)) skip <- 0L
  loc <- regmatches(core, regexpr("<location>[^<]*</location>", core))
  loc <- sub("</location>", "", sub(".*<location>", "", loc), fixed = TRUE)
  file <- files[basename(files) == basename(loc)]
  assertthat::assert_that(
    length(file) >= 1,
    msg = paste0(
      "The core file ", loc,
      " named in meta.xml is not in the zip file"
    )
  )
  x <- .ts_read_delim(file.path(dir, file[1]),
    sep = sep, header = FALSE,
    skip = skip
  )

  colnames(x) <- .ts_dwca_colnames(core, ncol(x))
  x
}

# The value of the attribute `name` in the XML `tag`, NA if it has none
.ts_xml_attr <- function(tag, name) {
  m <- regmatches(tag, regexpr(paste0(name, "=\"[^\"]*\""), tag))
  if (length(m) == 0) {
    return(NA_character_)
  }
  sub(paste0(name, "=\"([^\"]*)\""), "\\1", m)
}

# Name the `n` columns of the core table from the terms in meta.xml (`core` is
# the text of its core element). The id column is the taxonID unless a field
# says that it is something else.
.ts_dwca_colnames <- function(core, n) {
  fields <- regmatches(core, gregexpr("<field\\b[^>]*>", core))[[1]]
  idx <- as.integer(vapply(fields, .ts_xml_attr, "", name = "index"))
  term <- vapply(fields, .ts_xml_attr, "", name = "term")
  term <- sub("^.*[/#]", "", term)
  nm <- paste0("V", seq_len(n))
  ok <- !is.na(idx) & idx + 1 <= n
  nm[idx[ok] + 1] <- term[ok]
  id_tag <- regmatches(core, regexpr("<id\\b[^>]*>", core))
  if (length(id_tag) == 1 && !"taxonID" %in% nm) {
    id_idx <- suppressWarnings(as.integer(.ts_xml_attr(id_tag, "index")))
    if (!is.na(id_idx) && id_idx + 1 <= n && grepl(
      "^V[0-9]+$",
      nm[id_idx + 1]
    )) {
      nm[id_idx + 1] <- "taxonID"
    }
  }
  make.unique(nm)
}

# ---- R/ts_match_names.R
#' Match taxonomic names to a reference
#'
#' Allows for orthographic differences between query and reference by using
#' fuzzy matching on parsed taxonomic names.
#'
#' Names are matched in two steps:
#' 1. Scientific names are parsed into their component parts (genus, species,
#' variety, author, etc).
#' 2. Names are fuzzily matched following taxonomic rules using the component
#' parts.
#'
#' Parsing is fairly fast (much faster than matching) but can take some time if
#' the number of names is very large. If multiple queries will be made against
#' the same large reference (e.g., a database such as World Flora Online), it
#' is recommended to prepare the reference once with
#' \code{\link{ts_optimize_ref}()} and use the result as `reference`. That
#' saves parsing the reference and building its match keys on every call, so it
#' is the faster option. Alternatively, parse the names first using
#' \code{\link{ts_parse_names}()}, and use the results as input to `query`
#' and/or `reference`.
#'
#' `match_autonyms` is useful when the query and the reference do not agree on
#' whether to use names that have the same specific epithet and infraspecific
#' epithet (autonyms).
#'
#' @section Misapplied names and taxon concepts:
#' A name used for a different taxon than its author meant (`Dryopteris
#' carthusiana auct. non (Vill.) H.P.Fuchs`) or for a specific concept
#' (`Mikania aschersonii sensu Pruski`) is not the same name as the one with
#' the original author, and taxastand does not try to match it. The words
#' `auct.`, `sensu` and `non` (and the names after them) are read as part of the
#' author, so such a query only matches a reference name that has the same
#' text (or is within `max_dist`, for a fuzzy match); otherwise it is
#' `no_match`. If you want to match the name
#' anyway, remove these elements from the query first, or give the match with
#' `manual_match`. A reference may contain misapplied names (for example, rows
#' with `taxonomicStatus` "misapplied" in WFO); `ts_resolve_names()` treats them
#' like synonyms and reports the status in `matched_status`.
#'
#' @section Match types:
#' The `match_type` column says how a query was matched. Types are tried in
#' the order listed below, and the first one that finds a match is reported, so
#' earlier types are more certain than later ones. How much checking a result
#' needs depends on its type and side; see the table at the end of this
#' section. If several reference records are equally good at the
#' first type that matches (for example, two names that differ only in an *ex*
#' author), every one of them is returned, so the ambiguity is visible.
#'
#' For the types that ignore an element of the author (a basionym author, an
#' *in* or *ex* citation), the `match_side` column says which name had it:
#' `query`, `reference`, or `both`. It is `NA` for the other types. Most of the
#' time the side does not matter, but it tells you where to look when a match
#' needs checking (see the table at the end of this section).
#'
#' **Identical after normalization (safe to accept)**
#' - `exact`: all parts of the name, including the author, are identical.
#' - `autonym`: identical once an autonym (e.g. "Blechnum lunare var. lunare")
#'   is collapsed to the species name, "Blechnum lunare" (only when
#'   `match_autonyms` is `TRUE`).
#' - `punct`: identical after ignoring differences in spaces, periods,
#'   capitalization, and accented or other non-ASCII characters.
#' - `manual`: matched by the `manual_match` argument.
#'
#' **Differences in how the author is cited (usually safe)**
#' - `basionym`: identical once the basionym author, e.g. `(Turcz.)` in
#'   `Cardaminopsis umbrosa (Turcz.) Czerep.`, is dropped. `match_side` is the
#'   name that has the basionym author.
#' - `in_author`: identical once "in" elements (`Tagawa in Morton` becomes
#'   `Tagawa`) are dropped. `match_side` is the name that has the "in" element.
#' - `ex_validating`: identical once the first author of an "ex" citation is
#'   dropped, keeping the author after *ex*. In `Hook. ex Smith`, Hook.
#'   proposed the name but Smith validly published it, so under the botanical
#'   Code the name belongs to Smith: `Foo bar Hook. ex Smith` and `Foo bar
#'   Smith` are the same name. `match_side` is the name with the *ex*
#'   citation, or `both` if both names have one with the same author after
#'   *ex* but different authors before it (`Hook. ex Smith` and `DC. ex
#'   Smith`; the sources disagree about who proposed the name, which does not
#'   change the name). A basionym author in parentheses is kept.
#' - `rank`: identical except for the infraspecific rank (e.g. `var.` vs.
#'   `subsp.`).
#'
#' **The author before "ex" is used (check the result)**
#'
#' In an *ex* citation such as `Willd. ex Schkuhr`, the author before *ex*
#' proposed the name but did not validly publish it; under the botanical Code
#' the author after *ex* is the author of the name. These matches keep the
#' author before *ex*, so they are usually, but not always, the same name:
#' `Foo bar Willd.` could be a different name by Willd. If a query matches in
#' this way, look at the reference name and its author to decide whether it is
#' the name you meant. They are tried after `ex_validating`, so a reference
#' name with the author after *ex* is preferred when there is one.
#' - `ex_first`: identical once "in" and "ex" elements are dropped from one
#'   name: `Willd. ex Schkuhr` becomes `Willd.` `match_side` is the name with
#'   the *ex* citation.
#' - `basionym_in_ex`: identical once basionym authors and "in"/"ex" elements
#'   are dropped from both query and reference (`match_side` is `both`).
#'
#' **Canonical-name matches (the author is ignored; check the result)**
#'
#' The canonical name is genus + specific epithet + infraspecific epithet.
#' - `canonical`: canonical names are identical. Used automatically for
#'   queries without an author; for queries with an author, only when
#'   `match_canon = TRUE`. Several reference names can share a canonical name
#'   (homonyms), giving multiple hits.
#'
#' **Latin spelling variants (check the result)**
#' - `orthvar`: identical once standard Latin orthographic variants in the
#'   epithets are folded together: `ae`/`oe` = `e`, `y` = `i`, `ph` = `f`,
#'   `rh` = `r`, `th` = `t`, and a final `ii` = `i` (e.g. `sylvestris` and
#'   `silvestris`, `caerulea` and `coerulea`). For queries without an author,
#'   canonical names are compared. This can occasionally merge epithets that
#'   are genuinely different.
#'
#' **Fuzzy matches (misspellings; always verify)**
#' - `fuzzy`: query has an author; the whole name (author included) is within
#'   `max_dist` of a reference name.
#' - `fuzzy_canonical`: query has no author; the canonical names are within
#'   `max_dist`.
#'
#' **Fuzzy genus matches (misspelled genus; always verify)**
#' - `fuzzy_genus`: the genus of the query is not in the reference, but is
#'   within `max_dist_genus` of a reference genus, and the rest of the name then
#'   matches within `max_dist` (the total distance includes the genus edits).
#'
#' **No match**
#' - `no_match`: nothing in the reference was close enough.
#'
#' **What to do next, by match type and side**
#'
#' | `match_type` | `match_side` | Confidence | What to do |
#' |---|---|---|---|
#' | `exact`, `punct`, `autonym`, `rank`, `manual` | `NA` | High | Accept. |
#' | `basionym`, `in_author` | `query` or `reference` | High | Accept. If the side is `query`, the reference lacks an element you supplied; if `reference`, your query lacks one. |
#' | `ex_validating` | `query`, `reference` or `both` | High | Accept; the same name under the Code. |
#' | `ex_first` | `query` | Check | The reference has only the author who proposed the name. Check that the reference name is not a different name by the same author; the reference may be incomplete. |
#' | `ex_first` | `reference` | Check | Your query has only the author who proposed the name. Add the author who published it (after *ex*) if you can, and check the reference name. |
#' | `basionym_in_ex` | `both` | Check | Both names differ in several author elements; compare the authors. |
#' | `canonical`, `orthvar` | `NA` | Check | The author was ignored or an epithet spelling was folded; check the reference name and its author. |
#' | `fuzzy`, `fuzzy_canonical`, `fuzzy_genus` | `NA` | Low | Misspelling is assumed; always verify, using `dist` as a guide. |
#'
#' The table gives the usual confidence, not a guarantee. The `needs_review`
#' column is `TRUE` for the types marked "Check" or "Low", for any query with
#' more than one match, and for `no_match`, so you can filter on it instead of
#' reading the table: `results[which(results$needs_review), ]`.
#'
#' Fuzzy matching is computed with the
#' [Levenshtein distance](https://en.wikipedia.org/wiki/Levenshtein_distance)
#' (total insertions, deletions, and substitutions). The rules for authorship
#' fit plants, algae, and fungi, where the basionym author is given in
#' parentheses and the year is usually omitted; animal names, which normally
#' include the year, may match less well.
#'
#' @param query Character vector or dataframe; taxonomic names to be queried.
#' If a character vector, missing values not allowed and all values must be
#' unique.
#' If a dataframe, should be taxonomic names parsed with
#' \code{\link{ts_parse_names}()}.
#' @param ref  Character vector or dataframe; taxonomic names to use as
#' reference. If a character vector, missing values not allowed and all values
#' must be unique. If a dataframe, should be taxonomic names parsed with
#' \code{\link{ts_parse_names}()}. Can also be the output of
#' \code{\link{ts_optimize_ref}()}, which saves the work of preparing
#' the reference when matching several times against the same large reference.
#' @param manual_match Optional. Dataframe of manually matched names that will
#' override any results from name matching. Must include columns,
#' `query` and `match`. The values of `query` are compared with the query names
#' (the `name` column, when `query` is a dataframe).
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
#' genus-level fuzzy matching off. Default: 2.
#' @param transpositions Logical; count a swap of two adjacent letters (e.g.
#' `Qurecus` for `Quercus`, a common typing error) as one edit instead of two
#' when computing fuzzy-match distances (optimal string alignment distance
#' rather than plain Levenshtein distance). Set to `FALSE` for plain
#' Levenshtein distance, which is somewhat faster. Default: `FALSE`.
#' @param match_canon Logical; Allow a "canonical name" match if only the genus,
#' species epithet, and infraspecific epithet (if present) match exactly.
#' Default: to not allow such a match (`FALSE`).
#' @param match_autonyms Logical; match autonyms (names whose specific epithet
#' and infraspecific epithet are the same) with the species name.
#' Default: `FALSE`.
#' @param match_autonyms_exclude Character vector; taxonomic names to exclude
#' from `match_autonyms`. Any names used must match those in `query` exactly, or
#' they won't be excluded.
#' @param reference Alias of `ref`, the name used before taxastand 3.0.0; it
#' will be deprecated in a future version.
#' @param collapse_infra,collapse_infra_exclude Aliases of `match_autonyms` and
#' `match_autonyms_exclude`, kept so that existing code keeps working.
#' @param match_no_auth Alias of `match_canon`, kept so that existing code keeps
#' working. It was an option of earlier versions that `match_canon` now covers;
#' note that `match_canon` also allows canonical-name matches for queries that
#' have an author.
#' @param simple Logical; return the output in a simplified format with only the
#' query name, matched reference name, and match type. Default: `FALSE`.
#' @param tbl_out Logical vector of length 1; should a tibble be returned?
#' If `FALSE` (default), output will be a data.frame. This argument can
#' be controlled via the option `ts_tbl_out`; see Examples.
#' @param strip_qualifiers Logical; if `TRUE`, remove standalone
#' open-nomenclature qualifiers (`cf.`, `aff.`, `s.l.`/`sensu lato`,
#' `s.str.`/`sensu stricto`) from names before parsing. See
#' \code{\link{ts_parse_names}()} and its References section. Only has an
#' effect when `query`/`reference` is a character vector; ignored if
#' already-parsed data.frames are passed in. Default: `TRUE`.
#' @param exclude_placeholders Logical; exclude placeholder names such as
#' `"Genus sp."` or `"Genus indet."` (identification stopped above species
#' rank) with a warning, instead of matching them as if they were species. See
#' \code{\link{ts_parse_names}()}. Only has an effect when `query` is a
#' character vector. Default: `TRUE`.
#' @return Dataframe with the following columns (if `simple` is `FALSE`):
#' - query: Query name
#' - reference: Matched reference name
#' - match_type: Type of match (see the "Match types" section)
#' - dist: Edit distance between query and reference for fuzzy matches
#'   (`fuzzy`, `fuzzy_canonical`, `fuzzy_genus`), `NA` otherwise
#' - match_side: Which name had the element that the match type ignored
#'   (`query`, `reference` or `both`), `NA` when not applicable (see the "Match
#'   types" section). Not included if `simple` is `TRUE`.
#' - needs_review: `TRUE` if the result needs a look from you: the match types
#'   marked "Check" or "Low" in the table in the "Match types" section, any
#'   query that has more than one match (it is not known which is meant), and
#'   `no_match`. `FALSE` for the other matches. Not included if `simple` is
#'   `TRUE`.
#' - id_query: Unique ID of query
#' - id_ref: Unique ID of reference
#' - genus_hybrid_sign_query: Genus hybrid sign in query
#' - genus_name_query: Genus name of query
#' - species_hybrid_sign_query: Species hybrid sign in query
#' - specific_epithet_query: Specific epithet of query
#' - infraspecific_rank_query: Infraspecific rank of query
#' - infraspecific_epithet_query: Infraspecific epithet of query
#' - author_query: Taxonomic author of query
#' - genus_hybrid_sign_ref: Genus hybrid sign in reference
#' - genus_name_ref: Genus name of reference
#' - species_hybrid_sign_ref: Species hybrid sign in reference
#' - specific_epithet_ref: Specific epithet of reference
#' - infraspecific_rank_ref: Infraspecific rank of reference
#' - infraspecific_epithet_ref: Infraspecific epithet of reference
#' - author_ref: Taxonomic author of reference
#'
#' If `simple` is `TRUE`, only return the first three columns above.
#'
#' @references Sigovini, M., Keppel, E., & Tagliapietra, D. (2016). Open
#' Nomenclature in the biodiversity era. Methods in Ecology and Evolution,
#' 7(10), 1217-1225. \doi{10.1111/2041-210X.12594}
#'
#' @export
#' @examples
#' ts_match_names(
#'   "Crepidomanes minutus",
#'   c("Crepidomanes minutum", "Hymenophyllum polyanthos"),
#'   simple = TRUE
#' )
#'
#' # If names are too distant, they won't match
#' ts_match_names(
#'   query = "Crepidblah foo",
#'   reference = c("Crepidomanes minutum", "Hymenophyllum polyanthos"),
#'   simple = TRUE
#' )
#'
#' # But we can force a match manually
#' ts_match_names(
#'   query = "Crepidblah foo",
#'   reference = c("Crepidomanes minutum", "Hymenophyllum polyanthos"),
#'   manual_match = data.frame(
#'     query = c("Crepidblah foo"),
#'     match = c("Crepidomanes minutum")
#'   ),
#'   simple = TRUE
#' )
#'
#' # If you always want tibble output without specifying `tbl_out = TRUE`
#' # every time, set the option:
#' options(ts_tbl_out = TRUE)
#' ts_match_names(
#'   "Crepidomanes minutus",
#'   c("Crepidomanes minutum", "Hymenophyllum polyanthos")
#' )
#'
#' # Example using the match_autonyms argument
#' ts_match_names(
#'   c(
#'     "Crepidomanes minutus", "Blechnum lunare var. lunare",
#'     "Blechnum lunare", "Bar foo var. foo", "Bar foo"
#'   ),
#'   c(
#'     "Crepidomanes minutum", "Hymenophyllum polyanthos", "Blechnum lunare",
#'     "Bar foo"
#'   ),
#'   match_autonyms = TRUE,
#'   match_autonyms_exclude = "Bar foo var. foo",
#'   simple = TRUE
#' )
#'
ts_match_names <- function(
  query,
  ref,
  manual_match = NULL,
  max_dist = 3,
  max_dist_genus = 2,
  transpositions = FALSE,
  match_canon = FALSE,
  match_autonyms = FALSE,
  match_autonyms_exclude = NULL,
  simple = FALSE,
  tbl_out = getOption("ts_tbl_out", default = FALSE),
  strip_qualifiers = TRUE,
  exclude_placeholders = TRUE,
  collapse_infra = NULL,
  collapse_infra_exclude = NULL,
  reference = NULL,
  match_no_auth = NULL
) {
  match_canon <- .ts_alias_match_no_auth(
    match_canon, match_no_auth,
    missing(match_canon)
  )
  ref <- .ts_alias(ref, reference, missing(ref), "ref", "reference")
  match_autonyms <- .ts_alias(
    match_autonyms, collapse_infra, missing(match_autonyms),
    "match_autonyms", "collapse_infra"
  )
  match_autonyms_exclude <- .ts_alias(
    match_autonyms_exclude, collapse_infra_exclude,
    missing(match_autonyms_exclude),
    "match_autonyms_exclude", "collapse_infra_exclude"
  )
  ref <- .ts_ref_as_names(ref)
  .ts_check_match_args(
    query, ref, manual_match, max_dist, max_dist_genus, transpositions,
    match_canon, simple, tbl_out, match_autonyms,
    match_autonyms_exclude, strip_qualifiers
  )

  results <- .ts_match_core(
    query, ref, manual_match, max_dist, max_dist_genus, transpositions,
    match_canon, match_autonyms, match_autonyms_exclude, strip_qualifiers,
    exclude_placeholders
  )
  .ts_match_output(results, simple, tbl_out)
}

# Return only the main columns if `simple`, and a tibble if `tbl_out`
.ts_match_output <- function(results, simple, tbl_out) {
  results <- .ts_add_needs_review(results)
  if (simple) {
    results <- results[, c("query", "reference", "match_type")]
  }
  if (isTRUE(tbl_out)) {
    return(.ts_as_tibble(results))
  }
  results
}

# ---- Helpers for ts_match_names() --------------------------------------------

# The match types whose results should be checked before use: the "Check" and
# "Low" rows of the table in ?ts_match_names. The other types (including
# `manual`, chosen by the user) are accepted as they are.
.ts_review_types <- c(
  "ex_first", "basionym_in_ex", "canonical", "orthvar",
  "fuzzy", "fuzzy_canonical", "fuzzy_genus"
)

# Should a match be checked? A query with no match needs attention too. A query
# with several matches is always checked: it is not known which one is meant.
.ts_needs_review <- function(match_type, query) {
  out <- match_type %in% c(.ts_review_types, "no_match")
  if (!is.null(query)) {
    n_hits <- stats::ave(seq_along(query), query, FUN = length)
    out <- out | (n_hits > 1 & match_type != "no_match")
  }
  out
}

# Add the `needs_review` column after `match_side`
.ts_add_needs_review <- function(results) {
  results$needs_review <- .ts_needs_review(results$match_type, results$query)
  cols <- colnames(results)
  after <- match("match_side", cols)
  first <- cols[seq_len(after)]
  results[, c(first, "needs_review", setdiff(cols, c(first, "needs_review")))]
}

# Parse the query, run the matching and put the results in order (the
# arguments are those of ts_match_names())
.ts_match_core <- function(query, ref, manual_match, max_dist, max_dist_genus,
                           transpositions, match_canon, match_autonyms,
                           match_autonyms_exclude, strip_qualifiers,
                           exclude_placeholders) {
  q <- .ts_match_parse_query(
    query, manual_match, strip_qualifiers, exclude_placeholders
  )
  query_parsed_df <- q$parsed

  # Optionally collapse infraspecific name
  collapsed <- NULL
  if (isTRUE(match_autonyms)) {
    collapsed <- .ts_collapse_infra(query_parsed_df, match_autonyms_exclude)
    query_parsed_df <- collapsed$parsed
  }
  ref_prep <- .ts_prepare_reference(
    ref, query_parsed_df, max_dist_genus, strip_qualifiers
  )

  # With match_autonyms, also ask for the autonyms that the reference has
  variants <- NULL
  if (isTRUE(match_autonyms)) {
    variants <- .ts_autonym_variants(
      collapsed, match_autonyms_exclude, .ts_ref_autonym_keys(ref_prep)
    )
  }

  # Check that manually matched ref names are in data
  if (!is.null(manual_match)) {
    assertthat::assert_that(
      # (against the whole reference: ref_prep only has the genera that
      # could match a query, and a manual match can change the genus)
      isTRUE(all(manual_match$match %in% .ts_all_ref_names(ref))),
      msg = "One or more manually matched reference names not in reference data"
    )
  }

  results <- .ts_run_matching(
    query_parsed_df, variants, q$query, ref, ref_prep, max_dist, match_canon,
    max_dist_genus, transpositions
  )
  .ts_finish_matching(results, collapsed, manual_match, q$replacement)
}


# Parse or load the query names. For manual matches, the matched name is used
# instead of the query to generate an exact match. Returns the parsed names
# (`parsed`), the query that was parsed (`query`) and the replacements made
# for manual matches (`replacement`, NULL if none).
.ts_match_parse_query <- function(query, manual_match, strip_qualifiers,
                                  exclude_placeholders) {
  replacement <- NULL
  if (is.character(query)) {
    if (!is.null(manual_match)) {
      replacement <- .ts_manual_replacement(query, manual_match)
      query <- unique(replacement$query_new)
    }
    parsed <- ts_parse_names(
      query,
      strip_qualifiers = strip_qualifiers,
      exclude_placeholders = exclude_placeholders
    )
  } else {
    parsed <- query # already parsed
    if (!is.null(manual_match)) {
      parsed <- .ts_manual_parsed(
        parsed, manual_match, strip_qualifiers, exclude_placeholders
      )
    }
  }
  list(parsed = parsed, query = query, replacement = replacement)
}

# Run the matching stages (one row per match; see .ts_assemble() for the
# columns) and add back in the original search terms (query and reference)
.ts_run_matching <- function(query_parsed_df, variants, query, ref, ref_prep,
                             max_dist, match_canon, max_dist_genus,
                             transpositions) {
  parsed_all <- query_parsed_df
  if (!is.null(variants)) {
    parsed_all <- rbind(query_parsed_df, variants$parsed)
  }
  # nolint start: object_usage_linter.
  results <- .ts_match_parsed(
  # nolint end
    query = parsed_all,
    ref = ref_prep$parsed,
    ref_keys = ref_prep$keys,
    max_dist = max_dist,
    match_canon = match_canon,
    max_dist_genus = max_dist_genus,
    transpositions = transpositions
  )
  if (!is.null(variants)) {
    results <- .ts_use_autonym_variants(results, variants, query_parsed_df$id)
  }
  results$query <-
    query_parsed_df$name[match(results$id_query, query_parsed_df$id)]
  results$reference <- ref_prep$names[match(results$id_ref, ref_prep$ids)]
  .ts_front_cols(results)
}

# Add back in names that were duplicated due to collapsed infrasp names, and
# restore manual matches to the original query input (marking them as manual)
.ts_finish_matching <- function(results, collapsed, manual_match,
                                manual_replacement_df) {
  if (!is.null(collapsed)) {
    results <- .ts_expand_collapsed(results, collapsed)
  }
  if (!is.null(manual_match)) {
    results <- if (is.null(manual_replacement_df)) {
      .ts_mark_manual(results, manual_match)
    } else {
      .ts_restore_manual(results, manual_replacement_df, manual_match)
    }
  }
  results
}

# A Darwin Core table (one with `scientificName` but no parsed-name columns)
# is matched by its names, as ts_resolve_names() does; any other data frame
# must be parsed names, and anything else unusable gets a clear error
.ts_ref_as_names <- function(ref) {
  if (!inherits(ref, "data.frame")) return(ref)
  if ("genus_name" %in% colnames(ref)) return(ref)
  assertthat::assert_that(
    "scientificName" %in% colnames(ref),
    msg = paste(
      "ref is a data frame with neither parsed names (see ts_parse_names())",
      "nor a `scientificName` column"
    )
  )
  unique(ref$scientificName)
}

# Validate the arguments of ts_match_names()
.ts_check_match_args <- function(
  query, reference, manual_match, max_dist, max_dist_genus, transpositions,
  match_canon, simple, tbl_out, match_autonyms,
  match_autonyms_exclude, strip_qualifiers
) {
  assertthat::assert_that(
    is.character(query) | inherits(query, "data.frame"),
    msg = "query must be of class 'data.frame' or a character vector"
  )
  assertthat::assert_that(
    is.character(reference) | inherits(reference, "data.frame") |
      inherits(reference, "ts_reference"),
    msg = paste(
      "ref must be of class 'data.frame', a character vector,",
      "or the output of ts_optimize_ref()"
    )
  )
  assertthat::assert_that(
    assertthat::is.number(max_dist),
    assertthat::is.number(max_dist_genus),
    assertthat::is.flag(transpositions),
    is.logical(match_canon),
    is.logical(simple),
    assertthat::is.flag(tbl_out),
    assertthat::is.flag(match_autonyms),
    assertthat::is.flag(strip_qualifiers)
  )
  if (!is.null(match_autonyms_exclude)) {
    assertthat::assert_that(is.character(match_autonyms_exclude))
  }
  .ts_check_manual_match(manual_match)
  invisible(TRUE)
}

# Validate manual_match (NULL if there is none)
.ts_check_manual_match <- function(manual_match) {
  if (is.null(manual_match)) {
    return(invisible(TRUE))
  }
  assertthat::assert_that(
    isTRUE(inherits(manual_match, "data.frame")),
    msg = "manual_match must be of class 'data.frame'"
  )
  assertthat::assert_that(
    isTRUE(all(c("query", "match") %in% colnames(manual_match))),
    msg = "manual_match must have `query` and `match` columns"
  )
  assertthat::assert_that(
    is.character(manual_match$query),
    is.character(manual_match$match),
    assertthat::noNA(manual_match$query)
  )
  assertthat::assert_that(
    !anyDuplicated(manual_match$query),
    msg = "All values of manual_match$query must be unique"
  )
  invisible(TRUE)
}

# Data frame of each query and the name to match in its place (the manually
# matched name if there is one, else the query itself)
.ts_manual_replacement <- function(query, manual_match) {
  out <- data.frame(query_original = query)
  hit <- match(query, manual_match$query)
  out$query_new <- ifelse(is.na(hit), query, manual_match$match[hit])
  out
}

# Parsed (dataframe) query: for the rows named in manual_match, swap the parsed
# name parts for those of the manually matched name, keeping the row's name and
# id, so that matching finds an exact match (as for a character query)
.ts_manual_parsed <- function(parsed, manual_match, strip_qualifiers,
                              exclude_placeholders) {
  hit <- match(parsed$name, manual_match$query)
  rows <- which(!is.na(hit))
  if (!length(rows)) {
    return(parsed)
  }
  new_names <- manual_match$match[hit[rows]]
  not_parsed <- "One or more manually matched names could not be parsed"
  repl <- tryCatch(
    suppressWarnings(ts_parse_names(
      unique(new_names),
      strip_qualifiers = strip_qualifiers,
      exclude_placeholders = exclude_placeholders
    )),
    error = function(e) stop(not_parsed, call. = FALSE)
  )
  repl <- repl[match(new_names, repl$name), , drop = FALSE]
  assertthat::assert_that(!anyNA(repl$name), msg = not_parsed)
  parts <- intersect(setdiff(colnames(parsed), c("name", "id")), colnames(repl))
  parsed[rows, parts] <- repl[, parts]
  parsed
}

# Collapse the infraspecific epithet of queries where it is the same as the
# specific epithet (except for names in `exclude`), and drop the duplicate names
# this creates. Returns the reduced parsed names, the unmodified ones, and a map
# from the id of each dropped name to the id of the first identical one.
.ts_collapse_infra <- function(parsed, exclude) {
  original <- parsed
  same <- (parsed$specific_epithet == parsed$infraspecific_epithet) &
    !is.na(parsed$specific_epithet == parsed$infraspecific_epithet) &
    !parsed$name %in% exclude
  assertthat::assert_that(!anyNA(same))
  parsed$infraspecific_epithet[same] <- NA
  parsed$infraspecific_rank[same] <- NA
  namestring <- do.call(
    paste,
    c(
      unname(as.list(parsed[, c(
        "genus_hybrid_sign", "genus_name", "species_hybrid_sign",
        "specific_epithet", "infraspecific_rank", "infraspecific_epithet",
        "author"
      )])),
      sep = "_"
    )
  )
  key_id <- parsed$id[match(namestring, namestring)]
  list(
    parsed = parsed[!duplicated(namestring), ],
    original = original,
    id_map = data.frame(id_query = key_id, id = parsed$id),
    autonym_ids = original$id[same]
  )
}

# Extra queries for match_autonyms, so that an autonym in the reference can be
# found: a species-level query is also asked as an autonym ("Blechnum lunare"
# as "Blechnum lunare var. lunare"), and an autonym that was collapsed is also
# asked as it was written. Only those whose genus and species are an autonym in
# the reference (`ref_keys`) are kept. `base_id` is the id of the query each one
# stands for.
.ts_autonym_variants <- function(collapsed, exclude, ref_keys) {
  kept <- collapsed$parsed
  orig <- collapsed$original[match(kept$id, collapsed$original$id), ]
  was_autonym <- kept$id %in% collapsed$autonym_ids
  species_level <- !was_autonym & is.na(kept$infraspecific_epithet) &
    !is.na(kept$specific_epithet) & !kept$name %in% exclude
  literal <- orig[was_autonym, ]
  constructed <- kept[species_level, ]
  constructed$infraspecific_rank <- rep("var.", nrow(constructed))
  constructed$infraspecific_epithet <- constructed$specific_epithet
  parsed <- rbind(literal, constructed)
  base_id <- c(kept$id[was_autonym], kept$id[species_level])
  is_literal <- c(rep(TRUE, nrow(literal)), rep(FALSE, nrow(constructed)))
  keep <- .ts_autonym_key(parsed$genus_name, parsed$specific_epithet) %in%
    ref_keys
  if (!any(keep)) {
    return(NULL)
  }
  parsed <- parsed[keep, ]
  parsed$id <- paste0(base_id[keep], "-autonym")
  list(parsed = parsed, base_id = base_id[keep], literal = is_literal[keep])
}

# Key of a genus and specific epithet that is the same for spellings that
# differ only in punctuation, case or Latin orthographic variants
.ts_autonym_key <- function(genus, epithet) {
  genus[is.na(genus)] <- ""
  epithet[is.na(epithet)] <- ""
  # nolint start: object_usage_linter.
  paste0(.ts_depunct(genus), .ts_fold_orthography(.ts_depunct(epithet)))
  # nolint end
}

# Keys (see .ts_autonym_key()) of the genus and species of the autonyms in the
# reference
.ts_ref_autonym_keys <- function(ref_prep) {
  if (is.null(ref_prep$keys)) {
    p <- ref_prep$parsed
    genus <- p$genus_name
    epithet <- p$specific_epithet
    infra <- p$infraspecific_epithet
  } else {
    genus <- ref_prep$keys$fields$genus
    epithet <- ref_prep$keys$fields$epithet
    infra <- ref_prep$keys$fields$infra_epithet
  }
  infra[is.na(infra)] <- ""
  epithet[is.na(epithet)] <- ""
  # nolint start: object_usage_linter.
  epithet_key <- .ts_fold_orthography(.ts_depunct(epithet))
  infra_key <- .ts_fold_orthography(.ts_depunct(infra))
  # nolint end
  same <- nzchar(infra) & epithet_key == infra_key
  unique(.ts_autonym_key(genus[same], epithet[same]))
}

# Use the matches of the autonym variants for the queries that otherwise have
# no match, or only fuzzy matches. A constructed variant that matches exactly
# (or differs only in rank) is an `autonym` match; other match types are kept.
.ts_use_autonym_variants <- function(results, variants, query_ids) {
  is_variant <- results$id_query %in% variants$parsed$id
  base <- results[!is_variant, ]
  hits <- results[is_variant, ]
  hits <- hits[hits$match_type != "no_match" &
    !grepl("^fuzzy", hits$match_type), ]
  if (nrow(hits) == 0) {
    return(base)
  }
  i <- match(hits$id_query, variants$parsed$id)
  hits$id_query <- variants$base_id[i]
  hits$match_type[!variants$literal[i] &
    hits$match_type %in% c("exact", "rank")] <- "autonym"
  unresolved <- vapply(
    split(base$match_type, base$id_query),
    function(x) all(x == "no_match" | grepl("^fuzzy", x)),
    logical(1)
  )
  hits <- hits[hits$id_query %in% names(unresolved)[unresolved], ]
  if (nrow(hits) == 0) {
    return(base)
  }
  # the variant's own query fields are replaced by those of the query
  query_cols <- setdiff(
    grep("_query$", names(results), value = TRUE),
    "id_query"
  )
  hits[query_cols] <- base[match(hits$id_query, base$id_query), query_cols]
  out <- rbind(base[!base$id_query %in% hits$id_query, ], hits)
  out <- out[order(match(out$id_query, query_ids)), ]
  rownames(out) <- NULL
  out
}

# Parsed reference names (and, when available, their match keys), restricted to
# those that could match a query genus (see R/genus_filter.R) before the
# expensive parsing and key building. A character vector is wrapped in a
# temporary prepared reference, so there is a single code path; a prepared
# reference keeps what it has built for later calls. Returns the `ids` and
# `names` of the reference records, and their match `keys`; for a reference that
# was already parsed (a data frame of parsed names) `keys` is NULL and the
# records are returned as `parsed`.
.ts_prepare_reference <- function(
  reference, query_parsed_df, max_dist_genus, strip_qualifiers
) {
  if (inherits(reference, "data.frame")) {
    # IDs from ts_parse_names() are plain integers, the same as the query's, so
    # label the reference rows as the character path does ("ref-<row>")
    reference$id <- sprintf("ref-%d", seq_len(nrow(reference)))
    keep_keys <- .ts_genus_keep_keys(
      # nolint start: object_usage_linter.
      query_parsed_df, .ts_depunct(reference$genus_name), max_dist_genus
      # nolint end
    )
    parsed <- .ts_filter_parsed_reference(reference, keep_keys)
    return(list(
      ids = parsed$id, names = parsed$name, parsed = parsed, keys = NULL
    ))
  }
  if (!inherits(reference, "ts_reference")) {
    reference <- .ts_new_reference(reference, strip_qualifiers)
  }
  .ts_ref_subset(reference, query_parsed_df, max_dist_genus)
}

# Put the main result columns first
.ts_front_cols <- function(df) {
  front <- c("query", "reference", "match_type", "dist", "match_side")
  df[, c(front, setdiff(colnames(df), front))]
}

# Give every original query its results back, including the ones dropped as
# duplicates when infraspecific epithets were collapsed
.ts_expand_collapsed <- function(results, collapsed) {
  results_unexpanded <- results[, setdiff(colnames(results), "query")]
  out <- data.frame(
    query = collapsed$original$name,
    id = collapsed$original$id
  )
  out <- .ts_join(out, collapsed$id_map, "id", "id")
  out <- .ts_join(out, results_unexpanded, "id_query", "id_query")
  # An autonym that matched exactly only after being collapsed is not an exact
  # match of the name that was queried
  out$match_type[out$id %in% collapsed$autonym_ids &
    !is.na(out$match_type) & out$match_type == "exact" &
    is.na(out$infraspecific_epithet_ref)] <- "autonym"
  out$id <- NULL
  .ts_front_cols(out)
}

# Mark the matches of manually matched queries as "manual" (dataframe query)
.ts_mark_manual <- function(results, manual_match) {
  results$match_type[results$query %in% manual_match$query] <- "manual"
  results
}

# Restore the original query input for manual matches and mark those matches
# as "manual"
.ts_restore_manual <- function(results, manual_replacement_df, manual_match) {
  out <- .ts_join(
    manual_replacement_df, results, "query_new", "query",
    inner = TRUE
  )
  out$match_type <- ifelse(
    out$query_original %in% manual_match$query,
    "manual",
    out$match_type
  )
  out$query <- out$query_original
  out$query_original <- NULL
  out[, c("query", setdiff(colnames(out), "query"))]
}

# Every name in a reference (parsed dataframe, ts_reference or character
# vector), before any genus filtering
.ts_all_ref_names <- function(ref) {
  if (inherits(ref, "data.frame")) return(ref$name)
  if (inherits(ref, "ts_reference")) return(ref$names)
  ref
}

# ---- R/ts_parse_names.R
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

# ---- R/ts_resolve_names.R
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
#' effect when `query` is a character vector. Default: `TRUE`.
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
  strip_qualifiers = TRUE,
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

# ---- R/ts_sources.R
#' List the named sources of references
#'
#' The sources that \code{\link{ts_load_ref}()} can download by name, with their
#' licenses and how to cite them. Check the license of a source before reusing
#' its data.
#'
#' By default no internet is used. With `versions = TRUE`, the versions that can
#' be downloaded are looked up (one or two requests per source), which is useful
#' to choose the `version` of \code{\link{ts_load_ref}()} to use. This can
#' take some time (a few seconds, and longer with a slow connection).
#'
#' The sources `"itis"`, `"col"`, `"gbif"`, `"ncbi"`, `"ott"`, `"fb"` and
#' `"slb"` are snapshots made by the [taxadb](https://docs.ropensci.org/taxadb/)
#' project, kept at data.source.coop, a site that taxastand does not control.
#' If it cannot be reached, those sources fail (with a message that says so),
#' while `"wfo"` and `"ppg"` are not affected.
#'
#' The NCBI Taxonomy (`"ncbi"`) is filtered when it is loaded: only the
#' scientific names and their synonyms are kept. Common names, acronyms, BLAST
#' names, type material and the other name classes that are not scientific
#' names are removed, as are the "authority" entries that repeat a name with
#' its author (the author is already in the name's own entry). If you need the
#' unfiltered data, you will need to obtain it yourself (for example from the
#' [taxadb](https://docs.ropensci.org/taxadb/) snapshot) and give it to
#' \code{\link{ts_load_ref}()} as a `file`.
#'
#' @param versions Logical; also list the versions available to download?
#'   Needs internet. If a source cannot be reached, its versions are `NA` and a
#'   message says why. Default `FALSE`.
#' @param tidy Logical; return a "tidy" dataframe. If `versions` is `TRUE`,
#'   returns one row per version. Default `FALSE`.
#'
#' @return A dataframe with one row per source and these columns: `source` (the
#'   name to give to the `source` argument of \code{\link{ts_load_ref}()}),
#'   `name`, `description`, `license`, `citation` and `url`.
#'
#'   With `versions = TRUE`, the versions available to download for each source
#'   are shown, newest first. Printing the result shows only the latest
#'   versions of each source. To see all of them, also use `tidy = TRUE`.
#'
#'   With `tidy = TRUE`, the dataframe has one row per version, unless
#'   `versions = FALSE`.
#' @export
#' @examples
#' ts_show_ref_sources()
#'
#' @examplesIf interactive()
#' # Needs internet
#' ts_show_ref_sources(versions = TRUE)
#'
#' # One row per version
#' ts_show_ref_sources(versions = TRUE, tidy = TRUE)
ts_show_ref_sources <- function(versions = FALSE, tidy = FALSE) {
  assertthat::assert_that(
    assertthat::is.flag(versions), assertthat::noNA(versions),
    assertthat::is.flag(tidy), assertthat::noNA(tidy)
  )
  srcs <- .ts_sources()
  pick <- function(field) {
    vapply(srcs, function(s) s[[field]], character(1), USE.NAMES = FALSE)
  }
  out <- data.frame(
    source = names(srcs),
    name = pick("name"),
    description = pick("description"),
    license = pick("license"),
    citation = pick("citation"),
    url = pick("url"),
    stringsAsFactors = FALSE
  )
  if (versions) {
    out$versions <- .ts_look_up_versions(srcs)
  }
  if (tidy && !versions) {
    return(out) # one row per source, and no versions to spread over rows
  }
  if (tidy) {
    n <- lengths(out$versions)
    long <- out[rep(seq_len(nrow(out)), n), colnames(out) != "versions",
      drop = FALSE
    ]
    long$version <- unlist(out$versions, use.names = FALSE)
    rownames(long) <- NULL
    return(long)
  }
  class(out) <- c("ts_ref_sources", class(out))
  out
}

# The versions of each source (a list with the source ids as names; NA for a
# source that could not be reached, with one message for each kind of failure)
.ts_look_up_versions <- function(srcs) {
  .ts_state$taxadb_manifests <- NULL # look again for new versions
  looked_up <- lapply(srcs, function(s) {
    if (interactive()) .ts_inform("Looking up the versions of ", s$name, " ...")
    tryCatch(
      list(versions = s$list_versions(), error = NA_character_),
      error = function(e) {
        list(versions = NA_character_, error = conditionMessage(e))
      }
    )
  })
  errors <- vapply(looked_up, function(x) x$error, character(1))
  names(errors) <- vapply(srcs, function(s) s$name, character(1))
  errors <- errors[!is.na(errors)]
  # sources that share a lookup fail together
  for (msg in unique(errors)) {
    .ts_inform(
      "Could not list the versions of ",
      toString(names(errors)[errors == msg]), ": ", msg
    )
  }
  stats::setNames(lapply(looked_up, function(x) x$versions), names(srcs))
}

#' @export
print.ts_ref_sources <- function(x, ...) {
  cols <- c("source", "name", "description", "license", "citation", "url")
  if (!all(cols %in% colnames(x))) {
    return(NextMethod())
  }
  n_show <- 5
  for (i in seq_len(nrow(x))) {
    cat(x$source[i], ": ", x$name[i], "\n", sep = "")
    cat("  ", x$description[i], "\n", sep = "")
    cat("  License: ", x$license[i], "\n", sep = "")
    if ("versions" %in% colnames(x)) {
      v <- x$versions[[i]]
      line <- if (anyNA(v)) {
        "not available"
      } else if (length(v) > n_show) {
        paste0(
          toString(v[seq_len(n_show)]), ", ... (", length(v),
          " in total)"
        )
      } else {
        toString(v)
      }
      cat("  Versions: ", line, "\n", sep = "")
    }
    cat("  Cite: ", x$citation[i], "\n", sep = "")
    cat("  More: ", x$url[i], "\n", sep = "")
    if (i < nrow(x)) cat("\n")
  }
  invisible(x)
}

# World Flora Online and PPG, the two sources that are not in taxadb
.ts_source_wfo <- function() {
  list(
    name = "World Flora Online Plant List",
    description = paste0(
      "Plants (vascular plants and bryophytes); a new version every June ",
      "and December"
    ),
    license = "CC0 1.0",
    citation = paste0(
      "The World Flora Online Consortium. World Flora Online Plant List. ",
      "https://doi.org/10.5281/zenodo.7460141"
    ),
    url = "https://wfoplantlist.org/",
    resolve = .ts_resolve_wfo,
    list_versions = .ts_versions_wfo,
    keep = c(
      "taxonID", "scientificName", "scientificNameAuthorship", "taxonRank",
      "parentNameUsageID", "taxonomicStatus", "acceptedNameUsageID",
      "family", "subfamily", "tribe", "subtribe", "genus"
    )
  )
}

.ts_source_ppg <- function() {
  list(
    name = "Pteridophyte Phylogeny Group classification (PPG II)",
    description = "Ferns and lycophytes",
    license = "CC BY 4.0",
    citation = paste0(
      "Pteridophyte Phylogeny Group. PPG taxonomic database. ",
      "https://doi.org/10.5281/zenodo.22760360"
    ),
    url = "https://github.com/pteridogroup/ppg",
    resolve = .ts_resolve_ppg,
    list_versions = .ts_versions_ppg,
    keep = NULL
  )
}

# Registry of named sources. For each: descriptive fields, `resolve(version)`
# that returns the concrete `version` and the `url` of the file to download,
# `list_versions()` that returns the downloadable versions (newest first), and
# `keep`, the columns to read (NULL for all).
.ts_sources <- function() {
  list(
    wfo = .ts_source_wfo(),
    ppg = .ts_source_ppg(),
    itis = .ts_taxadb_source(
      "itis", "Integrated Taxonomic Information System (ITIS)",
      "All kingdoms, mostly North American taxa", "CC0 1.0",
      "https://www.itis.gov/"
    ),
    col = .ts_taxadb_source(
      "col", "Catalogue of Life (COL)",
      "All kingdoms", "CC BY 4.0", "https://www.catalogueoflife.org/"
    ),
    gbif = .ts_taxadb_source(
      "gbif", "GBIF Backbone Taxonomy",
      "All kingdoms", "CC BY 4.0", "https://www.gbif.org/"
    ),
    ncbi = .ts_taxadb_source(
      "ncbi", "NCBI Taxonomy",
      "Organisms in the sequence databases", "CC0 1.0",
      "https://www.ncbi.nlm.nih.gov/taxonomy",
      drop_status = .ts_ncbi_drop_status
    ),
    ott = .ts_taxadb_source(
      "ott", "Open Tree Taxonomy (OTT)",
      "All kingdoms, as used by the Open Tree of Life", "CC0 1.0",
      "https://tree.opentreeoflife.org/"
    ),
    fb = .ts_taxadb_source(
      "fb", "FishBase", "Fishes", "CC BY-NC 4.0", "https://fishbase.org/"
    ),
    slb = .ts_taxadb_source(
      "slb", "SeaLifeBase", "Marine organisms other than fishes",
      "CC BY-NC 4.0", "https://www.sealifebase.org/"
    )
  )
}

# The taxadb snapshots (https://docs.ropensci.org/taxadb/) are Parquet files,
# one per provider, in a public folder of data.source.coop. Each version of the
# snapshots has a `manifest.csv` that describes the files.
.ts_taxadb_base <- "https://data.source.coop/cboettig/taxadb/"

# NCBI gives every name a class. Only "scientific name" (accepted) and the
# synonym classes are names to match; the rest are not scientific names (common
# names, acronyms, BLAST names, type material) or only repeat a scientific name
# with its author ("authority"). They are removed when "ncbi" is loaded. The
# in-browser resolver's data (the taxastand-refs repository) is filtered the
# same way, so keep the two lists the same.
.ts_ncbi_drop_status <- c(
  "authority", "type material", "includes", "in-part", "common name",
  "genbank common name", "acronym", "blast name"
)

.ts_taxadb_source <- function(provider, name, description, license, url,
                              drop_status = NULL) {
  list(
    name = name,
    description = paste0(
      description, " (via taxadb",
      if (!is.null(drop_status)) "; non-scientific names removed",
      ")"
    ),
    drop_status = drop_status,
    license = license,
    citation = paste0(
      name, ", ", url, " Accessed through taxadb: Norman, K.E.A., ",
      "Chamberlain, S. & Boettiger, C. (2020) taxadb: A high-performance ",
      "local ",
      "taxonomic database interface. Methods in Ecology and Evolution 11: ",
      "1153-1159. https://doi.org/10.1111/2041-210X.13440"
    ),
    url = url,
    resolve = function(version) .ts_resolve_taxadb(provider, version),
    list_versions = function() .ts_versions_taxadb(provider),
    keep = c(
      "taxonID", "scientificName", "scientificNameAuthorship", "taxonRank",
      "parentNameUsageID", "taxonomicStatus", "acceptedNameUsageID",
      "kingdom", "phylum", "class", "order", "family", "genus"
    )
  )
}

# Versions of the taxadb snapshots that have a manifest, as a named list of
# manifests (dataframes), newest first. Kept for the session, because it is
# needed for each provider; `refresh = TRUE` looks again.
.ts_state <- new.env(parent = emptyenv())

.ts_taxadb_manifests <- function(refresh = FALSE) {
  if (!refresh && !is.null(.ts_state$taxadb_manifests)) {
    return(.ts_state$taxadb_manifests)
  }
  xml <- tryCatch(
    .ts_fetch_text(
      paste0(
        "https://data.source.coop/cboettig",
        "?list-type=2&prefix=taxadb/&delimiter=/"
      ),
      advice = ""
    ),
    error = function(e) {
      stop(.ts_taxadb_error(
        "Could not reach the taxadb snapshots on data.source.coop.",
        conditionMessage(e)
      ), call. = FALSE)
    }
  )
  versions <- unique(sub(
    "^<Prefix>taxadb/([^/]*)/</Prefix>$", "\\1",
    regmatches(xml, gregexpr("<Prefix>taxadb/[^/<]*/</Prefix>", xml))[[1]]
  ))
  manifests <- list()
  reasons <- character()
  for (v in versions) {
    m <- tryCatch(
      utils::read.csv(
        text = .ts_fetch_text(
          paste0(.ts_taxadb_base, v, "/manifest.csv"),
          advice = ""
        ),
        stringsAsFactors = FALSE, na.strings = ""
      ),
      error = function(e) {
        reasons[[v]] <<- conditionMessage(e)
        NULL
      }
    )
    if (is.null(m)) next
    if (all(c("provider", "schema") %in% colnames(m))) {
      manifests[[v]] <- m
    } else {
      reasons[[v]] <- paste0(
        "Could not use ", .ts_taxadb_base, v, "/manifest.csv: ",
        "it has no 'provider' and 'schema' columns."
      )
    }
  }
  if (length(manifests) == 0) {
    problem <- if (length(versions) == 0) {
      "Found no taxadb snapshots on data.source.coop."
    } else {
      paste0(
        "Could not read any of the ", length(versions),
        " taxadb snapshot(s) on data.source.coop."
      )
    }
    stop(.ts_taxadb_error(problem, unique(unname(reasons))[1]), call. = FALSE)
  }
  ord <- order(numeric_version(names(manifests), strict = FALSE),
    decreasing = TRUE
  )
  manifests <- manifests[ord]
  .ts_state$taxadb_manifests <- manifests
  manifests
}

# The message for any failure to use the taxadb snapshots: what failed, what
# the host provides and what still works, then the original reason (`detail`)
.ts_taxadb_error <- function(problem, detail = NULL) {
  paste0(
    problem, " They provide the ITIS, COL, GBIF, NCBI, OTT, FishBase and ",
    "SeaLifeBase sources. Your connection or the site may be down. ",
    "The 'wfo' and 'ppg' sources do not use this site, and `file` or `url` ",
    "in ts_load_ref() work with a Parquet file you downloaded yourself.",
    if (!is.null(detail) && !is.na(detail)) paste0("\nDetail: ", detail)
  )
}

# Versions of taxadb snapshots that have a Darwin Core table for the provider
# in a single Parquet file. (Older snapshots, such as 22.12, are split into many
# files; only the first would be read, so they are not offered.)
.ts_versions_taxadb <- function(provider) {
  manifests <- .ts_taxadb_manifests()
  has <- vapply(manifests, function(m) {
    parts <- if ("parts" %in% colnames(m)) m$parts else 1
    any(m$provider == provider & m$schema == "dwc" & parts == 1, na.rm = TRUE)
  }, logical(1))
  names(manifests)[has]
}

.ts_resolve_taxadb <- function(provider, version) {
  available <- .ts_versions_taxadb(provider)
  if (is.null(version)) version <- available[1]
  if (!version %in% available) {
    stop(
      "Version '", version, "' of the taxadb snapshots has no table for '",
      provider, "'. Versions you can use: ", toString(available),
      call. = FALSE
    )
  }
  m <- .ts_taxadb_manifests()[[version]]
  row <- m[m$provider == provider & m$schema == "dwc", , drop = FALSE][1, ]
  extra <- list()
  if ("upstream_version" %in% colnames(row) && !is.na(row$upstream_version)) {
    extra$upstream_version <- as.character(row$upstream_version)
  }
  list(
    version = version,
    url = paste0(
      .ts_taxadb_base, version, "/dwc_", provider,
      "_part_0.parquet"
    ),
    extra = extra
  )
}

# WFO is on Zenodo; every version is a record of the "concept" record 7460141.
# Only versions from 2022-12 on have the file `_DwC_backbone_R.zip`.
.ts_resolve_wfo <- function(version) {
  recs <- .ts_wfo_records(latest_only = is.null(version))
  if (!is.null(version)) {
    recs <- recs[recs$version == version, , drop = FALSE]
    if (nrow(recs) == 0) {
      stop(
        "WFO version '", version, "' was not found. Versions you can use: ",
        toString(.ts_versions_wfo()),
        call. = FALSE
      )
    }
  }
  list(
    version = recs$version[1],
    url = paste0(
      "https://zenodo.org/records/", recs$id[1],
      "/files/_DwC_backbone_R.zip?download=1"
    )
  )
}

# Downloadable versions of WFO, newest first
.ts_versions_wfo <- function() {
  .ts_wfo_records(latest_only = FALSE)$version
}

# Records (id, version, date) of the WFO versions that can be downloaded.
.ts_wfo_records <- function(latest_only) {
  recs <- .ts_zenodo_records(.ts_fetch_text(
    "https://zenodo.org/api/records/7460141/versions/latest"
  ))
  if (!latest_only) {
    # the list of versions is found from the latest record (25 per page is
    # more than WFO has)
    recs <- .ts_zenodo_records(.ts_fetch_text(paste0(
      "https://zenodo.org/api/records/", recs$id[1], "/versions?size=25"
    )))
  }
  recs <- recs[
    !is.na(recs$version) & grepl("^[0-9]{4}-[0-9]{2}$", recs$version) &
      recs$version >= "2022-12", ,
    drop = FALSE
  ]
  recs[order(recs$version, decreasing = TRUE), , drop = FALSE]
}

# Get record ids and versions from the JSON of Zenodo records (without a JSON
# parser: each record starts with its "id" followed by "conceptrecid")
.ts_zenodo_records <- function(json) {
  starts <- as.integer(gregexpr('"id": *[0-9]+, *"conceptrecid"', json)[[1]])
  if (starts[1] == -1L) {
    stop("Could not read the version information from Zenodo", call. = FALSE)
  }
  ends <- c(starts[-1] - 1L, nchar(json))
  blocks <- substring(json, starts, ends)
  version <- ifelse(
    grepl('"version": *"', blocks),
    sub('^.*?"version": *"([^"]*)".*$', "\\1", blocks, perl = TRUE),
    NA_character_
  )
  data.frame(
    id = sub('^"id": *([0-9]+).*$', "\\1", blocks),
    version = version,
    stringsAsFactors = FALSE
  )
}

# PPG is a GitHub repository; versions are release tags
.ts_resolve_ppg <- function(version) {
  if (is.null(version)) {
    json <- .ts_fetch_text(
      "https://api.github.com/repos/pteridogroup/ppg/releases/latest"
    )
    m <- regmatches(json, regexpr('"tag_name": *"[^"]*"', json))
    if (length(m) == 0) {
      stop("Could not find the latest PPG release on GitHub", call. = FALSE)
    }
    version <- sub('^"tag_name": *"([^"]*)"$', "\\1", m)
  }
  list(
    version = version,
    url = paste0(
      "https://raw.githubusercontent.com/pteridogroup/ppg/", version,
      "/data/ppg.csv"
    )
  )
}

# Release tags of PPG, newest first
.ts_versions_ppg <- function() {
  json <- .ts_fetch_text(
    "https://api.github.com/repos/pteridogroup/ppg/releases?per_page=100"
  )
  tags <- regmatches(json, gregexpr('"tag_name": *"[^"]*"', json))[[1]]
  if (length(tags) == 0) {
    stop("Could not find any PPG releases on GitHub", call. = FALSE)
  }
  sub('^"tag_name": *"([^"]*)"$', "\\1", tags) # GitHub lists newest first
}

# Read the text at a URL (for small files, such as JSON)
.ts_fetch_text <- function(link, advice = "\nCheck your internet connection.") {
  fail <- function(e) {
    stop(
      "Could not get ", link, ": ", conditionMessage(e), advice,
      call. = FALSE
    )
  }
  tryCatch(
    {
      con <- url(link, encoding = "UTF-8")
      on.exit(close(con), add = TRUE)
      paste(readLines(con, warn = FALSE), collapse = "\n")
    },
    error = fail,
    warning = fail
  )
}

# ---- R/ts_subset_ref.R
#' Keep one or more taxa (and their synonyms) from a taxonomic table
#'
#' Subsets a large table of taxonomic names to the members of one or more taxa
#' such as a family, so that a reference small enough for the task at hand can
#' be made. `ref` should be in Darwin Core format, or close to it (use `col_map`
#' for columns with other names). It can be used on the table before or after
#' \code{\link{ts_format_ref}()} (which keeps the hierarchy columns), with one
#' exception: if the table has only `parentNameUsageID` and no columns for
#' higher ranks, use `ts_subset_ref()` first. `ts_format_ref()` removes the rows
#' above species, which are needed to walk down from `taxon`.
#'
#' How members are found depends on the columns in `ref`:
#'
#' 1. If `ref` has columns for higher ranks (`kingdom`, `phylum`, `class`,
#'    `order`, `family`, `genus` and a few others), rows are kept when one of
#'    these columns is equal to `taxon`.
#' 2. Otherwise, if `ref` has a `parentNameUsageID` column, the accepted name
#'    `taxon` is looked up in `scientificName` (the author may follow it) and
#'    all of its descendants are kept.
#' 3. If `ref` has neither, there is no hierarchy to use and an error is raised.
#'
#' Next, synonyms of the kept names are added (through
#' `acceptedNameUsageID`), because synonyms often have no hierarchy columns.
#' Last, the accepted names that kept synonyms point to are added, even if they
#' are outside `taxon`, so that every synonym in the result has its accepted
#' name.
#'
#' @param ref Dataframe of taxonomic names in Darwin Core format, or close to
#'   it, with at least `taxonID` and `acceptedNameUsageID`, and either columns
#'   for higher ranks or `parentNameUsageID` (and `scientificName`).
#' @param taxon Character vector of taxon names to keep, such as
#'   `"Polypodiaceae"` or `c("Polypodiaceae", "Dryopteridaceae")`. Rows for
#'   all of them are kept.
#' @param rank Optional character; the rank of `taxon`, such as `"family"`.
#'   Use it when the same name is used at more than one rank. By default any
#'   rank matches.
#'
#' @param col_map Named character vector to map columns of `ref` to Darwin Core
#'   names, as in \code{\link{ts_format_ref}()}. The same `col_map` can be
#'   given to both functions. Default `NULL`.
#'
#' @return The rows of `ref` for the members of `taxon` and their synonyms, with
#'   the same columns as `ref`. A warning is given for any name in `taxon` that
#'   was not found; it is an error if none were found.
#' @export
#' @examples
#' x <- data.frame(
#'   taxonID = c("1", "2", "3", "4", "5"),
#'   acceptedNameUsageID = c("1", "2", "3", "1", "5"),
#'   taxonomicStatus = c(
#'     "accepted", "accepted", "accepted", "synonym", "accepted"
#'   ),
#'   scientificName = c(
#'     "Polypodium vulgare L.", "Pteris vittata L.", "Pteris cretica L.",
#'     "Polypodium rotundatum Willd.", "Equisetum arvense L."
#'   ),
#'   family = c(
#'     "Polypodiaceae", "Pteridaceae", "Pteridaceae", NA, "Equisetaceae"
#'   )
#' )
#' ts_subset_ref(x, "Pteridaceae")
#' ts_subset_ref(x, c("Polypodiaceae", "Equisetaceae"))
ts_subset_ref <- function(ref, taxon, rank = NULL, col_map = NULL) {
  assertthat::assert_that(
    inherits(ref, "data.frame"),
    is.character(taxon), length(taxon) >= 1, !anyNA(taxon), all(nzchar(taxon)),
    is.null(rank) || (is.character(rank) && length(rank) == 1 && !is.na(rank))
  )
  orig <- ref
  # nolint start: object_usage_linter.
  ref <- .ts_apply_col_map(ref, col_map)
  # nolint end
  need <- c("taxonID", "acceptedNameUsageID")
  missing_cols <- setdiff(need, colnames(ref))
  assertthat::assert_that(
    length(missing_cols) == 0,
    msg = paste0(
      "`ref` is missing required columns: ", toString(missing_cols)
    )
  )

  taxon <- unique(trimws(taxon))
  rank_cols <- intersect(.ts_subset_rank_columns(), colnames(ref))
  if (!is.null(rank)) rank <- tolower(trimws(rank))
  id <- as.character(ref$taxonID)

  hits <- .ts_subset_hits(ref, taxon, rank, id, rank_cols)
  keep <- hits$keep
  found <- hits$found

  if (!any(found)) {
    stop("None of `taxon` was found in `ref`.", call. = FALSE)
  }
  if (!all(found)) {
    warning(
      "Not found in `ref`: ", toString(taxon[!found]),
      call. = FALSE
    )
  }

  keep <- .ts_subset_add_synonyms(keep, ref, id)

  # rows of the original table, so the same `col_map` still works afterwards
  orig[keep, , drop = FALSE]
}

# Add the synonyms of the kept names, then the accepted names of kept synonyms
.ts_subset_add_synonyms <- function(keep, ref, id) {
  acc <- as.character(ref$acceptedNameUsageID)
  keep <- keep | (!is.na(acc) & acc %in% id[keep])
  keep | (id %in% acc[keep])
}

# Find the rows in the taxa, and which of the taxa were found: with the
# columns of higher ranks if there are any, else by walking down from the named
# taxon with parentNameUsageID
.ts_subset_hits <- function(ref, taxon, rank, id, rank_cols) {
  if (length(rank_cols) > 0 && (is.null(rank) || rank %in% rank_cols)) {
    return(.ts_subset_by_columns(
      ref, taxon, if (is.null(rank)) rank_cols else rank
    ))
  }
  if (all(c("parentNameUsageID", "scientificName") %in% colnames(ref))) {
    return(.ts_subset_by_parents(ref, taxon, rank, id))
  }
  stop(
    "Can't find the members of `taxon`: `ref` has no columns for higher ",
    "ranks (such as `family`) and no `parentNameUsageID` column, so there ",
    "is no hierarchy to subset with.",
    call. = FALSE
  )
}

# Rows in the taxa (`keep`) according to the columns of higher ranks, and which
# of the taxa were found (`found`)
.ts_subset_by_columns <- function(ref, taxon, cols) {
  found <- rep(FALSE, length(taxon))
  keep <- rep(FALSE, nrow(ref))
  for (col in cols) {
    v <- trimws(as.character(ref[[col]]))
    hit <- !is.na(v) & v %in% taxon
    keep <- keep | hit
    found <- found | taxon %in% v
  }
  list(keep = keep, found = found)
}

# Same, by finding the (accepted) taxa by name and walking down through
# parentNameUsageID
.ts_subset_by_parents <- function(ref, taxon, rank, id) {
  assertthat::assert_that(
    is.null(rank) || "taxonRank" %in% colnames(ref),
    msg = "`rank` was given but `ref` has no `taxonRank` column"
  )
  found <- rep(FALSE, length(taxon))
  nm <- trimws(as.character(ref$scientificName))
  accepted <- is.na(ref$acceptedNameUsageID) |
    as.character(ref$acceptedNameUsageID) == id
  start <- rep(FALSE, nrow(ref))
  for (i in seq_along(taxon)) {
    hit <- accepted & !is.na(nm) &
      (nm == taxon[i] | startsWith(nm, paste0(taxon[i], " ")))
    if (!is.null(rank)) hit <- hit & tolower(trimws(ref$taxonRank)) %in% rank
    hit[is.na(hit)] <- FALSE
    found[i] <- any(hit)
    start <- start | hit
  }
  parent <- as.character(ref$parentNameUsageID)
  keep <- start
  repeat {
    add <- !keep & !is.na(parent) & parent %in% id[keep]
    if (!any(add)) break
    keep <- keep | add
  }
  list(keep = keep, found = found)
}

# Columns that may hold the higher taxa of a name, used by ts_subset_ref()
.ts_subset_rank_columns <- function() {
  c(
    "kingdom", "phylum", "class", "order", "superfamily", "family",
    "subfamily", "tribe", "subtribe", "genus"
  )
}

# ---- R/utils.R
# Make a data frame of the names to parse, with a unique id for each. Checks
# that `taxa` is a character vector with no NAs and no duplicates (the id is the
# position of the name, so a repeated name would get two ids).
# Returns a data frame with columns `id` and `name`.
.ts_make_name_df <- function(taxa) {
  assertthat::assert_that(is.character(taxa))
  assertthat::assert_that(
    assertthat::noNA(taxa),
    msg = "Input taxa may not contain NAs"
  )
  assertthat::assert_that(
    !anyDuplicated(taxa),
    msg = "Input taxa must be unique"
  )

  # Format input names as data frame with unique ID (the position of the name
  # in the input, as a string: the matcher appends suffixes such as "-autonym")
  taxa_df <- data.frame(name = taxa)
  taxa_df$id <- as.character(seq_len(nrow(taxa_df)))

  taxa_df[, c("id", "name")]
}

# Add the column `result_type` to the results of name matching: "no_match",
# "single_match" or "mult_match", by the number of rows a query has.
.ts_classify_result <- function(match_results) {
  assertthat::assert_that(
    inherits(match_results, "data.frame"),
    msg = "match_results must be of class 'data.frame'"
  )
  result <- as.data.frame(match_results)
  n <- stats::ave(seq_len(nrow(result)), result$query, FUN = length)
  matched <- result$match_type != "no_match"
  result$result_type <- c("no_match", "single_match", "mult_match")[
    1L + matched + (matched & n > 1)
  ]
  assertthat::assert_that(
    !anyNA(result$result_type),
    msg = "result_type must not be NA"
  )
  result
}

# Left join of data frames `x` and `y` in base R (replaces dplyr joins).
# `y` rows matching a key in `x` are expanded (many-to-many as in dplyr); the
# key column of `y` is dropped. If `inner`, unmatched `x` rows are dropped.
.ts_join <- function(x, y, by_x, by_y, inner = FALSE) {
  x <- as.data.frame(x)
  y <- as.data.frame(y)
  rows_y <- split(seq_len(nrow(y)), y[[by_y]])
  hits <- rows_y[match(x[[by_x]], names(rows_y))]
  n_hit <- lengths(hits)
  xi <- rep(seq_len(nrow(x)), pmax(n_hit, 1L))
  yi <- unlist(lapply(hits, function(h) if (length(h)) h else NA_integer_),
    use.names = FALSE
  )
  out <- x[xi, , drop = FALSE]
  y <- y[, setdiff(colnames(y), by_y), drop = FALSE]
  for (col in colnames(y)) out[[col]] <- y[[col]][yi]
  if (inner) out <- out[n_hit[xi] > 0L, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Convert to a tibble (tibble is only a suggested package)
.ts_as_tibble <- function(x) {
  if (!requireNamespace("tibble", quietly = TRUE)) {
    stop(
      "Package 'tibble' is required for `tbl_out = TRUE`; ",
      "please install it.",
      call. = FALSE
    )
  }
  tibble::as_tibble(x)
}

# Use a renamed argument's old name. `old` is NULL unless the old name was
# given.
# When both are given they must agree.
.ts_alias <- function(new, old, new_missing, new_name, old_name) {
  if (is.null(old)) {
    return(new)
  }
  if (!new_missing && !identical(new, old)) {
    stop(
      "`", old_name, "` is an alias of `", new_name, "`; give only one of them",
      call. = FALSE
    )
  }
  old
}

# TEMPORARY: delete this helper, the `match_no_auth` argument of
# ts_match_names() and ts_resolve_names(), and the test of this helper when the
# alias is removed (#143). Handles `match_no_auth` as an alias of `match_canon`
# and says once per session that it is an alias.
.ts_session <- new.env(parent = emptyenv())

.ts_alias_match_no_auth <- function(match_canon, match_no_auth, canon_missing) {
  if (!is.null(match_no_auth) && !isTRUE(.ts_session$no_auth_told)) {
    .ts_inform(
      "`match_no_auth` was removed; it is now an alias of `match_canon`, ",
      "which also allows canonical-name matches for queries with an author. ",
      "Use `match_canon` instead."
    )
    .ts_session$no_auth_told <- TRUE
  }
  .ts_alias(
    match_canon, match_no_auth, canon_missing, "match_canon",
    "match_no_auth"
  )
}

# Messages -------------------------------------------------------------------

# Is the option `taxastand.verbosity` set to "quiet"? ("inform" by default.)
.ts_quiet <- function() {
  identical(getOption("taxastand.verbosity", "inform"), "quiet")
}

# Informational message, silenced by `options(taxastand.verbosity = "quiet")`
.ts_inform <- function(...) {
  if (!.ts_quiet()) message(...)
  invisible()
}

# Warning about names that were excluded; silenced by the option (or `quiet`)
.ts_warn <- function(...) {
  if (!.ts_quiet()) warning(..., call. = FALSE)
  invisible()
}

