test_that("Input checks work", {
  expect_error(
    ts_match_names(10, "Foogenus"),
    "query must be of class"
  )
  expect_error(
    ts_match_names("Foogenus", 10),
    "ref must be of class"
  )
  expect_error(
    ts_match_names(10, data.frame(scientificName = "Foogenus",
      stringsAsFactors = FALSE)),
    "query must be of class"
  )
  expect_error(
    ts_match_names(data.frame(genus = "Foogenus", stringsAsFactors = FALSE),
      10),
    "ref must be of class"
  )
})

test_that("Produces expected output", {
  match_res <- ts_match_names(
    "Crepidomanes minutus",
    "Crepidomanes minutum"
  )
  expect_s3_class(match_res, "data.frame")
  expect_snapshot(match_res)
})

test_that("Manually matched names work", {
  match_res <- ts_match_names(
    query = c("Crepidomanes minutus", "Hymeefee erae"),
    ref = c("Crepidomanes minutum", "Hymenophyllum polyanthos"),
    manual_match = data.frame(
      query = "Hymeefee erae",
      match = "Hymenophyllum polyanthos",
      stringsAsFactors = FALSE
    ),
    simple = TRUE
  )
  expect_snapshot(match_res)
})

test_that("Names that can't be parsed don't show up in results", {
  match_res <- ts_match_names(
    query = c(
      "Vanden kalamocarpa x Vanden nipponica x Vanden striata",
      "Crepidomanes minutus"
    ),
    ref = "Crepidomanes minutum",
    simple = TRUE,
    tbl_out = TRUE
  )
  expect_snapshot(match_res)
})

test_that("Manually matched names work with collapsed infrasp names", {
  match_res <- ts_match_names(
    query = c(
      "Crepidomanes minutus",
      "Crepidomanes minutawtaw",
      "Blechnum lunare var. lunare",
      "Blechnum lunare",
      "Bar foo var. foo",
      "Bar foo"
    ),
    ref = c(
      "Crepidomanes minutum",
      "Hymenophyllum polyanthos",
      "Blechnum lunare",
      "Bar foo"
    ),
    manual_match = data.frame(
      query = c("Bar foo var. foo", "Crepidomanes minutawtaw"),
      match = c("Bar foo", "Crepidomanes minutum"),
      stringsAsFactors = FALSE
    ),
    max_dist = 10,
    match_canon = FALSE,
    match_autonyms = TRUE,
    match_autonyms_exclude = NULL,
    simple = TRUE,
    tbl_out = TRUE
  )
  expect_snapshot(match_res)
})

test_that("collapsed autonyms that match exactly get match_type 'autonym'", {
  ref <- c("Blechnum lunare", "Foo bar")
  res <- ts_match_names(
    c(
      "Blechnum lunare var. lunare", "Blechnum lunare", "Foo bar var. bar",
      "Blechnum lunarr var. lunarr"
    ),
    ref,
    match_autonyms = TRUE, simple = TRUE
  )
  expect_identical(
    res$match_type,
    c("autonym", "exact", "autonym", "fuzzy_canonical")
  )
  # the plain species name is still exact, and the queries keep their text
  expect_identical(res$reference[1:2], c("Blechnum lunare", "Blechnum lunare"))
  expect_identical(res$query[1], "Blechnum lunare var. lunare")
  # an excluded name is not collapsed, so it matches exactly if it is present
  res_ex <- ts_match_names(
    "Blechnum lunare var. lunare", c(ref, "Blechnum lunare var. lunare"),
    match_autonyms = TRUE,
    match_autonyms_exclude = "Blechnum lunare var. lunare", simple = TRUE
  )
  expect_identical(res_ex$match_type, "exact")
  # without match_autonyms the autonym only matches if the reference has it
  res_no <- ts_match_names(
    "Blechnum lunare var. lunare", c(ref, "Blechnum lunare var. lunare"),
    simple = TRUE
  )
  expect_identical(res_no$match_type, "exact")
})

test_that("collapse_infra and collapse_infra_exclude still work as aliases", {
  q <- c("Blechnum lunare var. lunare", "Blechnum lunare", "Foo bar var. bar")
  ref <- c("Blechnum lunare", "Foo bar")
  new <- ts_match_names(
    q, ref,
    match_autonyms = TRUE, match_autonyms_exclude = "Foo bar var. bar"
  )
  old <- ts_match_names(
    q, ref,
    collapse_infra = TRUE, collapse_infra_exclude = "Foo bar var. bar"
  )
  expect_identical(old, new)
  expect_identical(old$match_type[1], "autonym")
  # the same value under both names is fine; different values are an error
  expect_identical(
    ts_match_names(q, ref, match_autonyms = TRUE, collapse_infra = TRUE),
    ts_match_names(q, ref, match_autonyms = TRUE)
  )
  expect_error(
    ts_match_names(q, ref, match_autonyms = TRUE, collapse_infra = FALSE),
    "alias of `match_autonyms`"
  )
  expect_error(
    ts_match_names(
      q, ref,
      match_autonyms = TRUE, match_autonyms_exclude = "Foo bar var. bar",
      collapse_infra_exclude = "Blechnum lunare var. lunare"
    ),
    "alias of `match_autonyms_exclude`"
  )
  # an alias is validated like the new name
  expect_error(
    ts_match_names("Foo bar", "Foo bar", collapse_infra_exclude = 1),
    "character vector"
  )
})

test_that("an open qualifier is stripped by default and can be kept", {
  ref <- c("Tectaria crenata", "Tectaria subvariolosa")
  match_res <- ts_match_names("Tectaria cf. crenata", ref, simple = TRUE)
  expect_identical(match_res$reference, "Tectaria crenata")
  expect_identical(match_res$match_type, "exact")
  kept <- ts_match_names(
    "Tectaria cf. crenata", ref, strip_qualifiers = FALSE, simple = TRUE
  )
  expect_false(identical(kept$match_type, "exact"))
})

test_that("strip_qualifiers = TRUE resolves an open qualifier correctly", {
  match_res <- ts_match_names(
    query = "Tectaria cf. crenata",
    ref = c("Tectaria crenata", "Tectaria subvariolosa"),
    strip_qualifiers = TRUE,
    simple = TRUE
  )
  expect_identical(match_res$reference, "Tectaria crenata")
  expect_identical(match_res$match_type, "exact")
})

test_that("Incorrectly specified manual match fails", {
  expect_error(
    ts_match_names(
      query = c("Crepidomanes minutus", "Hymeefee erae"),
      ref = c("Crepidomanes minutum", "Hymenophyllum polyanthos"),
      manual_match = data.frame(
        query = "Hymeefee erae",
        match = "Hymenophyllum poWHAT",
        stringsAsFactors = FALSE
      ),
      simple = TRUE
    ),
    "One or more manually matched reference names not in reference data"
  )
  expect_error(
    ts_match_names(
      query = c("Crepidomanes minutus", "Hymeefee erae"),
      ref = c("Crepidomanes minutum", "Hymenophyllum polyanthos"),
      manual_match = data.frame(
        query = c("Crepidomanes minutus", "Crepidomanes minutus"),
        match = c("Hymenophyllum polyanthos", "Crepidomanes minutum"),
        stringsAsFactors = FALSE
      ),
      simple = TRUE
    ),
    "All values of manual_match\\$query must be unique"
  )
  expect_error(
    ts_match_names(
      query = c("Crepidomanes minutus", "Hymeefee erae"),
      ref = c("Crepidomanes minutum", "Hymenophyllum polyanthos"),
      manual_match = data.frame(
        name = c("Hymenophyllum polyantha", "Crepidomanes minutu"),
        match = c("Hymenophyllum polyanthos", "Crepidomanes minutum"),
        stringsAsFactors = FALSE
      ),
      simple = TRUE
    ),
    "manual_match must have `query` and `match` columns"
  )
})

test_that("manual_match can hold names for queries not in this call", {
  # The reference is filtered to the genera that could match a query before
  # matching. A manual match for a query that is not being matched now can
  # point to a genus that no query has, so the manual matches are checked
  # against the whole reference (e.g. one table of manual matches used for
  # several batches of queries)
  ref <- data.frame(
    taxonID = c("1", "2", "3"),
    acceptedNameUsageID = c(NA, NA, NA),
    taxonomicStatus = c("accepted", "accepted", "accepted"),
    scientificName = c(
      "Gymnosphaera boivinii (Mett. ex Ettingsh.) Tardieu",
      "Hymenophyllum polyanthos (Sw.) Sw.",
      "Crepidomanes minutum (Blume) K.Iwats."
    ),
    stringsAsFactors = FALSE
  )
  manual <- data.frame(
    query = c("Cyathea boiviniiformis", "Hymeefee erae"),
    match = c(
      "Gymnosphaera boivinii (Mett. ex Ettingsh.) Tardieu",
      "Hymenophyllum polyanthos (Sw.) Sw."
    ),
    stringsAsFactors = FALSE
  )
  refs <- list(
    character = ref$scientificName,
    parsed = ts_parse_names(ref$scientificName),
    optimized = ts_optimize_ref(ref)
  )
  q <- c("Hymeefee erae", "Crepidomanes minutum (Blume) K.Iwats.")
  for (r in names(refs)) {
    res <- ts_match_names(q, refs[[r]], manual_match = manual, simple = TRUE)
    expect_identical(res$match_type, c("manual", "exact"), label = r)
    expect_identical(
      res$reference,
      c("Hymenophyllum polyanthos (Sw.) Sw.", ref$scientificName[3]),
      label = r
    )
  }
  # a match name that is in no genus of the reference still fails
  bad <- manual
  bad$match[1] <- "Gymnosphaera nonexistens Foo"
  expect_error(
    ts_match_names(q, refs$optimized, manual_match = bad),
    "One or more manually matched reference names not in reference data"
  )
})

test_that("manual_match works when the query is a parsed dataframe", {
  q <- c("Crepidomanes minutus", "Hymeefee erae", "Hymenophyllum polyantha")
  ref <- c("Crepidomanes minutum", "Hymenophyllum polyanthos")
  manual <- data.frame(
    query = c("Hymeefee erae", "Not in query"),
    match = c("Hymenophyllum polyanthos", "Crepidomanes minutum"),
    stringsAsFactors = FALSE
  )
  cols <- c("query", "reference", "match_type", "dist")
  from_chr <- ts_match_names(q, ref, manual_match = manual)
  from_df <- ts_match_names(ts_parse_names(q), ref, manual_match = manual)
  expect_identical(from_df[, cols], from_chr[, cols])
  expect_identical(
    from_df$match_type[from_df$query == "Hymeefee erae"], "manual"
  )
  expect_identical(
    from_df$reference[from_df$query == "Hymeefee erae"],
    "Hymenophyllum polyanthos"
  )
  # the other names are matched as usual
  others <- from_df$match_type[from_df$query != "Hymeefee erae"]
  expect_false("manual" %in% others)
})

test_that("manual_match with a parsed query works with collapsed infrasp", {
  q <- c(
    "Crepidomanes minutus", "Crepidomanes minutawtaw",
    "Blechnum lunare var. lunare", "Blechnum lunare",
    "Bar foo var. foo", "Bar foo"
  )
  ref <- c(
    "Crepidomanes minutum", "Hymenophyllum polyanthos", "Blechnum lunare",
    "Bar foo"
  )
  manual <- data.frame(
    query = c("Bar foo var. foo", "Crepidomanes minutawtaw"),
    match = c("Bar foo", "Crepidomanes minutum"),
    stringsAsFactors = FALSE
  )
  args <- list(
    ref = ref, manual_match = manual, max_dist = 10,
    collapse_infra = TRUE, simple = TRUE
  )
  from_chr <- do.call(ts_match_names, c(list(query = q), args))
  from_df <- do.call(ts_match_names, c(list(query = ts_parse_names(q)), args))
  expect_identical(from_df, from_chr)
})

test_that("manual_match with a parsed query respects strip_qualifiers", {
  q <- "Tectaria cf. zzzz"
  ref <- c("Tectaria crenata", "Tectaria subvariolosa")
  # the query name is compared as given (the qualifier is kept in `name`)
  manual <- data.frame(query = "Tectaria cf. zzzz", match = "Tectaria crenata",
    stringsAsFactors = FALSE)
  res <- ts_match_names(
    ts_parse_names(q, strip_qualifiers = TRUE), ref,
    manual_match = manual, strip_qualifiers = TRUE, simple = TRUE
  )
  expect_identical(res$match_type, "manual")
  expect_identical(res$reference, "Tectaria crenata")
})

test_that("a manually matched name that cannot be parsed is an error", {
  ref <- c("Crepidomanes minutum", "Foo !!! ???")
  expect_error(
    ts_match_names(
      ts_parse_names("Hymeefee erae"), ref,
      manual_match = data.frame(query = "Hymeefee erae", match = "Foo !!! ???",
        stringsAsFactors = FALSE)
    ),
    "could not be parsed"
  )
})

test_that("ts_match_names accepts pre-parsed query and reference", {
  q <- c("Crepidomanes minutus", "Hymenophyllum polyanthos")
  r <- c("Crepidomanes minutum", "Hymenophyllum polyanthos")
  direct <- ts_match_names(q, r, simple = TRUE)
  parsed <- ts_match_names(
    ts_parse_names(q), ts_parse_names(r), simple = TRUE
  )
  expect_identical(parsed, direct)
  expect_identical(
    ts_match_names(q, ts_parse_names(r), simple = TRUE), direct
  )
})

test_that("ts_match_names validates match_autonyms_exclude", {
  expect_error(
    ts_match_names("Foo bar", "Foo bar", match_autonyms_exclude = 1),
    "character vector"
  )
})

test_that("tbl_out = TRUE returns a tibble", {
  skip_if_not_installed("tibble")
  q <- "Crepidomanes minutus"
  r <- "Crepidomanes minutum"
  expect_s3_class(ts_parse_names(q, tbl_out = TRUE), "tbl_df")
  expect_s3_class(ts_match_names(q, r, tbl_out = TRUE), "tbl_df")
  data(filmy_taxonomy)
  expect_s3_class(
    ts_resolve_names("Gonocormus minutum", filmy_taxonomy, tbl_out = TRUE),
    "tbl_df"
  )
})

test_that("tbl_out = TRUE without tibble installed gives a clear error", {
  local_mocked_bindings(requireNamespace = function(...) FALSE,
    .package = "base")
  expect_error(
    ts_parse_names("Crepidomanes minutum", tbl_out = TRUE),
    "tibble"
  )
})

test_that("`reference` still works as an alias of `ref`", {
  q <- "Gonocormus minutum"
  r <- unique(filmy_taxonomy$scientificName)
  expect_identical(
    ts_match_names(q, reference = r, simple = TRUE),
    ts_match_names(q, ref = r, simple = TRUE)
  )
  expect_error(
    ts_match_names(q, ref = r, reference = "Other name", simple = TRUE),
    "alias of `ref`"
  )
})

test_that("`match_no_auth` still works as an alias of `match_canon`", {
  .ts_session$no_auth_told <- TRUE
  q <- "Foo bar Zed."
  ref <- "Foo bar L."
  expect_identical(
    ts_match_names(q, ref, max_dist = 0)$match_type, "no_match"
  )
  old <- ts_match_names(q, ref, max_dist = 0, match_no_auth = TRUE)
  expect_identical(old$match_type, "canonical")
  expect_identical(old, ts_match_names(q, ref, max_dist = 0,
    match_canon = TRUE))
  expect_identical(
    ts_resolve_names(q, data.frame(
      taxonID = "1", acceptedNameUsageID = NA_character_,
      taxonomicStatus = "accepted", scientificName = ref,
      stringsAsFactors = FALSE
    ), max_dist = 0, match_no_auth = TRUE)$resolved_name,
    ref
  )
  expect_error(
    ts_match_names(q, ref, match_canon = FALSE, match_no_auth = TRUE),
    "alias of `match_canon`"
  )
})

test_that("using `match_no_auth` says once that it is an alias", {
  withr::local_options(taxastand.verbosity = "inform")
  .ts_session$no_auth_told <- NULL
  expect_message(
    ts_match_names("Foo bar", "Foo bar", match_no_auth = TRUE),
    "alias of `match_canon`"
  )
  expect_no_message(ts_match_names("Foo bar", "Foo bar", match_no_auth = TRUE))
  .ts_session$no_auth_told <- NULL
  expect_no_message(ts_match_names("Foo bar", "Foo bar"))
})

test_that("match_autonyms also finds an autonym in the reference", {
  ref <- c("Blechnum lunare var. lunare (Sw.) Hook.", "Foo bar subsp. bar L.")
  res <- ts_match_names(
    c(
      "Blechnum lunare (Sw.) Hook.", "Blechnum lunare", "Foo bar L.",
      "Quercus robur"
    ),
    ref,
    match_autonyms = TRUE
  )
  expect_identical(res$match_type, c("autonym", "canonical", "autonym",
    "no_match"))
  expect_identical(res$reference[1:3], c(ref[1], ref[1], ref[2]))
  # the query columns describe the query, not the variant that was tried
  expect_true(all(is.na(res$infraspecific_epithet_query)))
  expect_identical(res$infraspecific_epithet_ref[1], "lunare")
  # off by default
  expect_identical(
    ts_match_names("Blechnum lunare (Sw.) Hook.", ref)$match_type, "no_match"
  )
  # an excluded name is not tried as an autonym
  expect_identical(
    ts_match_names(
      "Blechnum lunare (Sw.) Hook.", ref,
      match_autonyms = TRUE,
        match_autonyms_exclude = "Blechnum lunare (Sw.) Hook."
    )$match_type,
    "no_match"
  )
})

test_that("match_autonyms keeps a species match over a reference autonym", {
  ref <- c("Blechnum lunare (Sw.) Hook.",
    "Blechnum lunare var. lunare (Sw.) Hook.")
  res <- ts_match_names("Blechnum lunare (Sw.) Hook.", ref,
    match_autonyms = TRUE)
  expect_identical(res$match_type, "exact")
  expect_identical(res$reference, ref[1])
})

test_that("an autonym query matches an autonym in the reference literally", {
  ref <- "Blechnum lunare var. lunare (Sw.) Hook."
  res <- ts_match_names(ref, ref, match_autonyms = TRUE)
  expect_identical(res$match_type, "exact")
  expect_identical(res$reference, ref)
})

test_that("ts_resolve_names resolves an autonym in the reference", {
  tax <- data.frame(
    taxonID = c("1", "2"), acceptedNameUsageID = c(NA, "1"),
    taxonomicStatus = c("accepted", "synonym"),
    scientificName = c("Foo bar L.", "Foo baz subsp. baz Sm."),
    stringsAsFactors = FALSE
  )
  res <- ts_resolve_names("Foo baz Sm.", tax, match_autonyms = TRUE)
  expect_identical(res$resolved_name, "Foo bar L.")
  expect_identical(res$match_type, "autonym")
})

test_that("reference autonyms are found for spelling variants and all forms", {
  ref <- c("Foo silvestris var. silvestris L.", "Bar baz L.")
  res <- ts_match_names("Foo sylvestris L.", ref, match_autonyms = TRUE)
  expect_identical(res$match_type, "orthvar")
  expect_identical(res$reference, ref[1])
  # the same result for a prepared reference and for parsed reference names
  prep <- ts_optimize_ref(ref)
  expect_identical(
    ts_match_names("Foo silvestris L.", prep, match_autonyms = TRUE)$match_type,
    "autonym"
  )
  expect_identical(
    ts_match_names(
      "Foo silvestris L.", ts_parse_names(ref), match_autonyms = TRUE
    )$match_type,
    "autonym"
  )
  # a reference without autonyms is not affected
  expect_identical(
    ts_match_names("Quercus robur L.", ref, match_autonyms = TRUE)$match_type,
    "no_match"
  )
})

test_that("a manual_match with no matching query changes nothing", {
  ref <- c("Pteris vittata L.", "Pteris cretica L.")
  parsed <- ts_parse_names("Pteris vittata L.")
  plain <- ts_match_names(parsed, ref)
  with_manual <- ts_match_names(
    parsed, ref,
    manual_match = data.frame(
      query = "Nothing here", match = "Pteris cretica L.",
      stringsAsFactors = FALSE
    )
  )
  expect_identical(with_manual[colnames(plain)], plain)
})

test_that("match_autonyms leaves a query alone when no variant matches", {
  ref <- c("Blechnum lunare var. lunare (L.) Bar", "Pteris vittata L.")
  res <- ts_match_names(
    "Blechnum lunare Zzzzzzzzzz", ref,
    match_autonyms = TRUE, match_canon = FALSE, max_dist = 0
  )
  expect_identical(res$match_type, "no_match")
})

test_that("match_side says which name had the ignored element (#167)", {
  res <- suppressMessages(ts_match_names(
    c(
      "Foo bar Hook. ex Smith", "Foo baz L.", "Foo qux Smith",
      "Foo quux L.", "Foo corge Hook. ex Smith"
    ),
    c(
      "Foo bar Smith", "Foo baz (L.) L.", "Foo qux Hook. ex Smith",
      "Foo quux L.", "Foo corge DC. ex Smith"
    )
  ))
  expect_identical(
    res$match_type,
    c("ex_validating", "basionym", "ex_validating", "exact", "ex_validating")
  )
  expect_identical(
    res$match_side, c("query", "reference", "reference", NA, "both")
  )
  # ts_resolve_names() carries the column through, and simple = TRUE drops it
  expect_false("match_side" %in% names(
    suppressMessages(ts_match_names("Foo bar L.", "Foo bar L.", simple = TRUE))
  ))
})

# One query/reference pair per match type
match_type_cases <- list(
  exact = c("Foo bar L.", "Foo bar L."),
  autonym = c("Foo baz var. baz", "Foo baz"),
  punct = c("Foo qux Smith", "Foo qux  smith"),
  basionym = c("Foo quux (Hook.) Sm.", "Foo quux Sm."),
  in_author = c("Foo corge Tagawa in Morton", "Foo corge Tagawa"),
  ex_validating = c("Foo grault Hook. ex Smith", "Foo grault Smith"),
  rank = c("Foo garply var. alba Kunth", "Foo garply subsp. alba Kunth"),
  ex_first = c("Foo waldo Willd.", "Foo waldo Willd. ex Schkuhr"),
  basionym_in_ex = c("Foo fred (A.) Hook. ex Smith", "Foo fred (B.) Hook."),
  canonical = c("Foo plugh", "Foo plugh Sw."),
  orthvar = c("Foo sylvestris", "Foo silvestris"),
  fuzzy = c("Foo thud L.", "Foo thude L."),
  fuzzy_canonical = c("Foo thud", "Foo thude"),
  fuzzy_genus = c("Fooo xyzzy", "Foo xyzzy"),
  no_match = c("Zzz nomatch", "Foo bar L.")
)

test_that("documented match types are exactly those returned (#163)", {
  cases <- match_type_cases
  returned <- vapply(names(cases), function(type) {
    res <- ts_match_names(
      cases[[type]][1], cases[[type]][2],
      match_autonyms = TRUE, max_dist = 2, max_dist_genus = 2
    )
    res$match_type[1]
  }, character(1))
  expect_identical(unname(returned), names(cases))

  manual <- ts_match_names(
    "Zzz nomatch", "Foo bar L.",
    manual_match = data.frame(
      query = "Zzz nomatch", match = "Foo bar L.", stringsAsFactors = FALSE
    )
  )
  expect_identical(manual$match_type, "manual")

  # Types listed in the help page for ts_match_names()
  rd <- tryCatch(
    tools::Rd_db("taxastand")[["ts_match_names.Rd"]],
    error = function(e) NULL
  )
  skip_if(is.null(rd), "taxastand is not installed; cannot read its help")
  rd_text <- paste(as.character(rd), collapse = "")
  documented <- unique(regmatches(
    rd_text,
    gregexpr("(?<=\\\\item \\\\code\\{)[a-z_]+(?=\\}: )", rd_text, perl = TRUE)
  )[[1]])
  expect_setequal(documented, c(names(cases), "manual"))
})

test_that("needs_review is TRUE for types to check, FALSE for others (#72)", {
  expected <- c(
    exact = FALSE, autonym = FALSE, punct = FALSE, basionym = FALSE,
    in_author = FALSE, ex_validating = FALSE, rank = FALSE,
    ex_first = TRUE, basionym_in_ex = TRUE, canonical = TRUE, orthvar = TRUE,
    fuzzy = TRUE, fuzzy_canonical = TRUE, fuzzy_genus = TRUE, no_match = TRUE
  )
  expect_setequal(names(expected), names(match_type_cases))
  for (type in names(match_type_cases)) {
    res <- ts_match_names(
      match_type_cases[[type]][1], match_type_cases[[type]][2],
      match_autonyms = TRUE, max_dist = 2, max_dist_genus = 2
    )
    expect_identical(res$match_type[1], type)
    expect_identical(res$needs_review, unname(expected[type]), label = type)
  }
  # the column follows match_side, and `simple` leaves it out
  res <- ts_match_names("Foo bar L.", "Foo bar L.")
  expect_identical(
    colnames(res)[1:6],
    c("query", "reference", "match_type", "dist", "match_side", "needs_review")
  )
  expect_false(
    "needs_review" %in%
      colnames(ts_match_names("Foo bar", "Foo bar", simple = TRUE))
  )
  # a manual match was chosen by the user
  manual <- ts_match_names(
    "Zzz nomatch", "Foo bar L.",
    manual_match = data.frame(
      query = "Zzz nomatch", match = "Foo bar L.", stringsAsFactors = FALSE
    )
  )
  expect_false(manual$needs_review)
})

test_that("a query with several matches always needs review (#72)", {
  # two reference names that differ only in an ex author: both are returned
  res <- ts_match_names(
    c("Foo bar Smith", "Foo baz L."),
    c("Foo bar Hook. ex Smith", "Foo bar DC. ex Smith", "Foo baz L.")
  )
  expect_identical(
    res$match_type[res$query == "Foo bar Smith"], rep("ex_validating", 2)
  )
  expect_true(all(res$needs_review[res$query == "Foo bar Smith"]))
  expect_false(res$needs_review[res$query == "Foo baz L."])
})

test_that("ts_resolve_names() reports needs_review for resolved names (#72)", {
  ref <- data.frame(
    taxonID = c("1", "2"), acceptedNameUsageID = c("1", "1"),
    taxonomicStatus = c("accepted", "synonym"),
    scientificName = c("Foo bar L.", "Foo baz Sm."),
    stringsAsFactors = FALSE
  )
  res <- ts_resolve_names(c("Foo bar L.", "Foo bax Sm.", "Zzz nomatch"), ref)
  expect_false(res$needs_review[res$query == "Foo bar L."])
  expect_true(res$needs_review[res$query == "Foo bax Sm."])
  expect_true(res$needs_review[res$query == "Zzz nomatch"])
})

test_that("a Darwin Core table works as ref, with and without manual_match", {
  mm <- data.frame(
    query = "Foo bar", match = "Hymenophyllum polyanthos (Sw.) Sw.",
    stringsAsFactors = FALSE
  )
  res <- ts_match_names(
    "Foo bar", filmy_taxonomy, manual_match = mm, simple = TRUE
  )
  expect_identical(res$match_type, "manual")
  expect_identical(res$reference, mm$match)
  expect_identical(
    ts_match_names("Hymenophyllum wilsonii Hook.", filmy_taxonomy)$match_type,
    "exact"
  )
})

test_that("a data frame neither parsed nor Darwin Core gets a clear error", {
  expect_error(
    ts_match_names("Foo bar", data.frame(x = 1)), "scientificName"
  )
})

test_that("ts_resolve_names() takes manual_match", {
  mm <- data.frame(
    query = "Foo bar", match = "Hymenophyllum polyanthos (Sw.) Sw.",
    stringsAsFactors = FALSE
  )
  res <- ts_resolve_names("Foo bar", filmy_taxonomy, manual_match = mm)
  expect_identical(res$match_type, "manual")
  expect_false(is.na(res$resolved_name))
  expect_error(
    ts_resolve_names(
      ts_match_names("Foo bar", filmy_taxonomy, manual_match = mm),
      filmy_taxonomy, manual_match = mm
    ),
    "character vector"
  )
})

test_that("misapplied names (auct., sensu, non) are not matched to the name", {
  ref <- c(
    "Dryopteris carthusiana (Vill.) H.P.Fuchs", "Mikania aschersonii Hieron."
  )
  query <- c(
    "Dryopteris carthusiana auct.",
    "Dryopteris carthusiana auct. non (Vill.) H.P.Fuchs",
    "Mikania aschersonii sensu Pruski"
  )
  res <- ts_match_names(query, ref)
  expect_identical(res$match_type, rep("no_match", 3))
})
