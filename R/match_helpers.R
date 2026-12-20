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
#' @param query,ref Data frames of parsed names (see `ts_parse_names()`). IDs
#'   must differ between the two tables, or hits with the same ID are dropped.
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
# The self-match exclusion (a hit whose reference ID equals the query ID is
# dropped) comes from the taxon-tools gawk script this matcher was ported
# from; its purpose is not recorded. The public functions cannot trigger it:
# query IDs are row numbers from ts_parse_names() and reference IDs are
# always "ref-<row>", so they never collide. Only a direct call of the
# internal .ts_match_parsed() with the same IDs on both sides can.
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
# The self-match exclusion (a hit whose reference ID equals the query ID is
# dropped) comes from the taxon-tools gawk script this matcher was ported
# from; its purpose is not recorded. The public functions cannot trigger it:
# query IDs are row numbers from ts_parse_names() and reference IDs are
# always "ref-<row>", so they never collide. Only a direct call of the
# internal .ts_match_parsed() with the same IDs on both sides can.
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
