test_that(".ts_depunct handles mixed ASCII and non-ASCII input", {
  x <- c("Plain (L.) Name", "Café Müll.", "A×b", "", "plain")
  expect_identical(
    .ts_depunct(x),
    c("plainlname", "cafemull", "a×b", "", "plain")
  )
  # Result must not depend on what else is in the vector
  expect_identical(.ts_depunct(x[2]), .ts_depunct(x)[2])
})

test_that(".ts_match_parsed returns the documented columns", {
  ref <- c("r1||Foo||bar|||L.", "r2||Foo||baz|||Sm.")
  res <- match_rec("q1||Foo||bar|||L.", ref)
  expect_s3_class(res, "data.frame")
  expect_identical(nrow(res), 1L)
  expect_identical(res$match_type, "exact")
  expect_identical(res$id_ref, "r1")
  expect_identical(res$author_ref, "L.")
  expect_true(is.na(res$infraspecific_rank_ref))
  expect_identical(ncol(res), 19L)
  expect_true(is.na(res$dist))
})

test_that(".ts_match_parsed: every reference record sharing a key is returned", {
  ref <- c("r1||Foo||bar|||L.", "r2||Foo||bar|||L.")
  res <- match_rec("q1||Foo||bar|||L.", ref)
  expect_identical(res$id_ref, c("r1", "r2"))
  expect_identical(res$match_type, c("exact", "exact"))
  res2 <- match_rec("q1||Foo||bar|||L.", rev(ref))
  expect_setequal(res2$id_ref, c("r1", "r2"))
})

test_that(".ts_match_parsed: ties at the author/form stages return all records", {
  # Each case: type, side, query, reference
  cases <- list(
    list("punct", NA, "q1||Foo||bar|||Willd,",
      c("r1||Foo||bar|||Willd.", "r2||Foo||bar|||Willd")),
    list("ex_validating", "reference", "q1||Foo||bar|||Less.",
      c("r1||Foo||bar|||Willd. ex Less.", "r2||Foo||bar|||DC. ex Less.")),
    list("ex_first", "reference", "q1||Foo||bar|||Willd.",
      c("r1||Foo||bar|||Willd. ex Less.", "r2||Foo||bar|||Willd. ex DC.")),
    list("in_author", "reference", "q1||Foo||bar|||Willd.",
      c("r1||Foo||bar|||Willd. in Less.", "r2||Foo||bar|||Willd. in DC.")),
    list("basionym", "reference", "q1||Foo||bar|||Willd.",
      c("r1||Foo||bar|||(L.) Willd.", "r2||Foo||bar|||(DC.) Willd.")),
    list("rank", NA, "q1||Foo||bar|f.|baz|Willd.",
      c("r1||Foo||bar|var.|baz|Willd.", "r2||Foo||bar|subsp.|baz|Willd."))
  )
  for (case in cases) {
    for (r in list(case[[4]], rev(case[[4]]))) {
      res <- match_rec(case[[3]], r)
      expect_setequal(res$id_ref, c("r1", "r2"))
      expect_true(all(res$match_type == case[[1]]), info = case[[1]])
      expect_true(all(res$match_side %in% case[[2]]), info = case[[1]])
    }
  }
})

test_that(".ts_match_parsed: unmatched query gives one no_match row", {
  res <- match_rec(
    c("q1||Zzz||yyy|||X.", "q2||Foo||bar|||L."),
    "r1||Foo||bar|||L."
  )
  expect_identical(res$match_type, c("no_match", "exact"))
  expect_true(is.na(res$id_ref[1]))
  expect_true(is.na(res$genus_name_ref[1]))
})

test_that(".ts_match_parsed: fuzzy matches can return several rows per query", {
  ref <- c("r1||Foo||bart|||L.", "r2||Foo||barn|||L.", "r3||Foo||zzzzzz|||L.")
  res <- match_rec("q1||Foo||bar|||L.", ref, max_dist = 3)
  expect_identical(res$match_type, c("fuzzy", "fuzzy"))
  expect_setequal(res$id_ref, c("r1", "r2"))
})

test_that(".ts_match_parsed: fuzzy hits are returned in reference order", {
  ref <- c("r9||Foo||barn|||L.", "r10||Foo||bart|||L.", "r2||Foo||barx|||L.")
  res <- match_rec("q1||Foo||bar|||L.", ref, max_dist = 3)
  expect_identical(res$id_ref, c("r9", "r10", "r2"))
})

test_that(".ts_match_parsed: author-less queries match on canonical name", {
  ref <- c(
    "r1||Foo||bart|||Smith",
    "r2||Foo||barn|||Jones",
    "r3||Foo||zzzzzz|||Smith"
  )
  # Misspelled, author-less: author differences must not count
  res <- match_rec("q1||Foo||bar|||", ref, max_dist = 1)
  expect_identical(res$match_type, c("fuzzy_canonical", "fuzzy_canonical"))
  expect_identical(res$id_ref, c("r1", "r2"))
  # Exact canonical name wins over looser hits and all of them are returned
  ref2 <- c(ref, "r4||Foo||bar|||Brown", "r5||Foo||bar|||Green")
  res2 <- match_rec("q1||Foo||bar|||", ref2, max_dist = 3)
  expect_identical(res2$match_type, c("canonical", "canonical"))
  expect_identical(res2$id_ref, c("r4", "r5"))
  # With an author, matching is still on the whole name (author counts)
  res3 <- match_rec("q1||Foo||bar|||Smyth", ref2, max_dist = 1)
  expect_identical(res3$match_type, "no_match")
})

test_that(".ts_match_parsed: plain Levenshtein distance, no trailing penalty", {
  # The reference is the query plus extra trailing text, so the distance is
  # exactly max_dist, which is accepted.
  res <- match_rec("q1||Foo||bar|||Sm", "r1||Foo||bar|||Smit", max_dist = 2)
  expect_identical(res$match_type, "fuzzy")
  res2 <- match_rec("q1||Foo||bar|||Sm", "r1||Foo||bar|||Smith",
    max_dist = 3)
  expect_identical(res2$match_type, "fuzzy")
  # One below the distance is still a non-match
  res3 <- match_rec("q1||Foo||bar|||Sm", "r1||Foo||bar|||Smith",
    max_dist = 2)
  expect_identical(res3$match_type, "no_match")
})

test_that(".ts_osa counts an adjacent swap as one edit", {
  osa <- function(a, b) .ts_osa(strsplit(a, "", fixed = TRUE)[[1]], b)
  expect_identical(osa("qurecus", "quercus"), 1L)
  expect_identical(osa("abc", "axc"), 1L)
  expect_identical(osa("abcd", "badc"), 2L)
  expect_identical(osa("abc", "abc"), 0L)
  expect_identical(osa("ab", "xyz"), 3L)
})

test_that(".ts_match_parsed: dist column and swap-aware distance", {
  ref <- c("r1||Foo||quercus|||L.", "r2||Foo||quercxx|||L.")
  q <- "q1||Foo||qurecus|||L."
  swap <- match_rec(q, ref, max_dist = 1, transpositions = TRUE)
  expect_identical(swap$match_type, "fuzzy")
  expect_identical(swap$id_ref, "r1")
  expect_identical(swap$dist, 1L)
  # plain Levenshtein (the default): a swap is two edits
  plain <- match_rec(q, ref, max_dist = 1)
  expect_identical(plain$match_type, "no_match")
  plain2 <- match_rec(q, ref, max_dist = 2)
  expect_identical(plain2$dist, 2L)
  # exact matches have no distance
  expect_true(is.na(match_rec("q||Foo||quercus|||L.", ref)$dist))
})

test_that(".ts_match_parsed: dist is set for author-less and genus fuzzy hits", {
  ref <- c("r1||Foo||quercus|||L.", "r2||Barus||zzz|||L.")
  canon <- match_rec(
    "q1||Foo||qurecus|||", ref, max_dist = 2, transpositions = TRUE
  )
  expect_identical(canon$match_type, "fuzzy_canonical")
  expect_identical(canon$dist, 1L)
  genus <- match_rec(
    "q1||Fo||quercus|||L.", ref, max_dist = 3, max_dist_genus = 2
  )
  expect_identical(genus$match_type, "fuzzy_genus")
  expect_identical(genus$dist, 1L)
})

test_that(".ts_fold_orthography folds Latin spelling variants", {
  expect_identical(
    .ts_fold_orthography(c("sylvestris", "silvestris", "caeruleus", "coeruleus",
      "ceruleus")),
    c("silvestris", "silvestris", "ceruleus", "ceruleus", "ceruleus")
  )
  expect_identical(.ts_fold_orthography(c("thalii", "rhodo", "phyllum")), c("tali",
    "rodo", "fillum"))
  # only a final ii is folded
  expect_identical(.ts_fold_orthography("iinus"), "iinus")
})

test_that(".ts_match_parsed: orthvar for Latin spelling variants", {
  ref <- c("r1||Foo||sylvestris|||L.", "r2||Foo||caeruleus|||Sm.")
  # with the same author
  res <- match_rec("q1||Foo||silvestris|||L.", ref)
  expect_identical(res$match_type, "orthvar")
  expect_identical(res$id_ref, "r1")
  expect_true(is.na(res$dist))
  # without an author (canonical name)
  res <- match_rec("q1||Foo||coeruleus|||", ref)
  expect_identical(res$match_type, "orthvar")
  expect_identical(res$id_ref, "r2")
  # identical names stay exact; spelling variants never override exact
  res <- match_rec(c("q1||Foo||sylvestris|||L.",
    "q2||Foo||silvestris|||L."),
    c(ref, "r3||Foo||silvestris|||L."))
  expect_identical(res$match_type, c("exact", "exact"))
  expect_identical(res$id_ref, c("r1", "r3"))
})

test_that(".ts_match_parsed: orthvar also applies to infraspecific epithets", {
  ref <- "r1||Foo||bar|var.|sylvestris|L."
  res <- match_rec("q1||Foo||bar|var.|silvestris|L.", ref)
  expect_identical(res$match_type, "orthvar")
})

test_that(".ts_match_parsed: match_canon matches on canonical name only", {
  ref <- "r1||Foo||bar|||L."
  far <- "q1||Foo||bar|||Zzzzzzzzzzz."
  expect_identical(match_rec(far, ref)$match_type, "no_match")
  res <- match_rec(far, ref, match_canon = TRUE)
  expect_identical(res$match_type, "canonical")
  expect_identical(res$id_ref, "r1")
  # auct. queries are never fuzzy-matched, only canonically (if allowed)
  auct <- "q1||Foo||bar|||auct."
  expect_identical(match_rec(auct, ref)$match_type, "no_match")
  expect_identical(match_rec(auct, ref, match_canon = TRUE)$match_type,
    "canonical")
})

test_that(".ts_match_parsed: a name never matches itself", {
  rec <- "a||Foo||bar|||L."
  expect_identical(match_rec(rec, rec)$match_type, "no_match")
  expect_identical(match_rec("a||Foo||bar|||", rec)$match_type, "no_match")
})

test_that(".ts_match_parsed handles no queries; .ts_osa handles empty strings", {
  res <- match_rec(character(0), "r1||Foo||bar|||L.")
  expect_identical(nrow(res), 0L)
  expect_identical(ncol(res), 19L)
  expect_identical(.ts_osa(character(0), "ab"), 2L)
  expect_identical(.ts_osa(c("a", "b"), ""), 2L)
})

test_that(".ts_parse_name_strings returns the seven parts, NA where absent or failed", {
  res <- .ts_parse_name_strings(c(
    "Foo x bar var. baz (L.) Sm.", "Foo bar", "Foo", "Foo bar|baz L.", "x Foo bar"
  ))
  expect_identical(colnames(res), .ts_name_parts)
  expect_identical(
    unlist(res[1, ], use.names = FALSE),
    c(NA, "Foo", "\u00d7", "bar", "var.", "baz", "(L.) Sm.")
  )
  expect_identical(
    unlist(res[2, ], use.names = FALSE),
    c(NA, "Foo", NA, "bar", NA, NA, NA)
  )
  # no species epithet, a pipe in the name: not parsed
  expect_true(all(is.na(res[3:4, ])))
  expect_identical(res$genus_hybrid_sign[5], "\u00d7")
})

test_that(".ts_parse_name_strings returns nothing for no names", {
  res <- .ts_parse_name_strings(character(0))
  expect_identical(nrow(res), 0L)
  expect_identical(colnames(res), .ts_name_parts)
})

# ---- Speed-ups that must not change results ----------------------------------

test_that("the length bound loses no fuzzy hit", {
  set.seed(1)
  rand <- function(n) {
    vapply(
      seq_len(n),
      function(i) {
        paste(sample(letters[1:4], sample(3:12, 1), replace = TRUE),
          collapse = "")
      },
      ""
    )
  }
  r <- unique(rand(300))
  for (max_dist in c(0, 1, 2, 3)) {
    m <- new.env()
    m$max_dist <- max_dist
    for (transpositions in c(FALSE, TRUE)) {
      m$transpositions <- transpositions
      for (q in rand(15)) {
        d <- .ts_fuzzy_dist(m, q, r)
        full <- if (transpositions) {
          vapply(r, function(x) .ts_osa(strsplit(q, "", fixed = TRUE)[[1]], x),
            0, USE.NAMES = FALSE)
        } else {
          as.integer(adist(q, r))
        }
        expect_identical(which(!is.na(d) & d <= max_dist),
          which(full <= max_dist))
        hit <- which(full <= max_dist)
        expect_identical(d[hit], as.integer(full[hit]))
      }
    }
  }
})

test_that("a reference key lookup returns all records and handles NA", {
  m <- new.env()
  m$ref <- list(
    id = c("a", "b", "c", "d"),
    key = function(method) c("x", "y", "x", NA)
  )
  got <- .ts_lookup(m, c("x", "x", "z", NA, "y"), "exact")
  expect_equal(got, list(c("a", "c"), c("a", "c"), character(0), "d", "b"),
               ignore_attr = TRUE)
  m$ref <- list(id = character(), key = function(method) character())
  expect_equal(lengths(.ts_lookup(m, c("x", "y"), "exact")), c(0L, 0L),
               ignore_attr = TRUE)
})

test_that(".ts_depunct treats 'and' and 'et' between authors as '&'", {
  expect_identical(
    .ts_depunct(c("Smith and Jones", "Smith et Jones", "Smith et. Jones")),
    rep("smith&jones", 3)
  )
  # Only whole words: names containing 'and' or 'et' are unchanged
  expect_identical(.ts_depunct("Anderson Fetid"), "andersonfetid")
})

test_that("authors written with 'and' match authors written with '&'", {
  res <- suppressMessages(ts_match_names(
    "Foo bar (Smith and Jones) Lee", "Foo bar (Smith & Jones) Lee"
  ))
  expect_identical(res$match_type, "punct")
})

test_that(".ts_match_parsed: 'A ex B' matches 'B', the author who published it", {
  res <- match_rec("q1||Foo||bar|||Hook. ex Smith", "r1||Foo||bar|||Smith")
  expect_identical(res$match_type, "ex_validating")
  expect_identical(res$match_side, "query")
  res <- match_rec("q1||Foo||bar|||Smith", "r1||Foo||bar|||Hook. ex Smith")
  expect_identical(res$match_type, "ex_validating")
  expect_identical(res$match_side, "reference")
  # a basionym author stays; an author that is only "ex B" works too
  res <- match_rec(
    "q1||Foo||bar|||(L.) Hook. ex Smith", "r1||Foo||bar|||(L.) Smith"
  )
  expect_identical(res$match_type, "ex_validating")
  expect_identical(res$match_side, "query")
  res <- match_rec("q1||Foo||bar|||ex Smith", "r1||Foo||bar|||Smith")
  expect_identical(res$match_type, "ex_validating")
  expect_identical(res$match_side, "query")
  # an author that merely contains the letters "ex" is not changed
  res <- match_rec("q1||Foo||bar|||Alex", "r1||Foo||bar|||Al")
  expect_false(any(grepl("ex_validating", res$match_type, fixed = TRUE)))
})

test_that(".ts_match_parsed: both names with an ex author and the same published author", {
  # The sources disagree about the first author: a separate, lower-ranked type
  res <- match_rec(
    "q1||Foo||bar|||Hook. ex Smith", "r1||Foo||bar|||DC. ex Smith"
  )
  expect_identical(res$match_type, "ex_validating")
  expect_identical(res$match_side, "both")
  # first author missing in one of them
  res <- match_rec(
    "q1||Foo||bar|||Hook. ex Smith", "r1||Foo||bar|||ex Smith"
  )
  expect_identical(res$match_type, "ex_validating")
  expect_identical(res$match_side, "both")
  # different published authors do not match
  res <- match_rec(
    "q1||Foo||bar|||Hook. ex Smith", "r1||Foo||bar|||Hook. ex Jones"
  )
  expect_false(any(grepl("ex_validating", res$match_type, fixed = TRUE)))
})

test_that(".ts_match_parsed: 'A ex B' prefers 'B' to 'A' when both are in the reference", {
  res <- match_rec(
    "q1||Foo||bar|||Hook. ex Smith",
    c("r1||Foo||bar|||Hook.", "r2||Foo||bar|||Smith")
  )
  expect_identical(res$id_ref, "r2")
  expect_identical(res$match_type, "ex_validating")
  expect_identical(res$match_side, "query")
  # with only the first author in the reference, it still matches, as exin
  res <- match_rec("q1||Foo||bar|||Hook. ex Smith", "r1||Foo||bar|||Hook.")
  expect_identical(res$match_type, "ex_first")
  expect_identical(res$match_side, "query")
})

test_that("ts_match_names: 'A ex B' matches 'B'", {
  res <- suppressMessages(
    ts_match_names("Foo bar Hook. ex Smith", "Foo bar Smith")
  )
  expect_identical(res$match_type, "ex_validating")
  expect_identical(res$match_side, "query")
})

test_that("the basionym_in_ex key drops both the basionym author and the ex/in citation (#174)", {
  # Real name from the Catalogue of Life (filmy_taxonomy). The reference has
  # a basionym author and an "ex" citation; sub() removed only the first.
  res <- suppressMessages(ts_match_names(
    c(
      "Hymenophyllum magellanicum Willd.",
      "Hymenophyllum magellanicum Willd. ex Kunze"
    ),
    "Hymenophyllum magellanicum (Desv.) Willd. ex Kunze"
  ))
  expect_identical(res$match_type, c("basionym_in_ex", "basionym"))
})

test_that("the matcher requires a data frame with the parsed-name columns", {
  expect_error(
    .ts_match_parsed("Foogenus", rec("r1||Foo||bar|||L.")),
    "df must be of class 'data\\.frame'"
  )
  partial <- data.frame(
    id = "1", genus_hybrid_sign = "x", stringsAsFactors = FALSE
  )
  expect_error(
    .ts_match_parsed(partial, rec("r1||Foo||bar|||L.")),
    "df must include the following columns"
  )
})
