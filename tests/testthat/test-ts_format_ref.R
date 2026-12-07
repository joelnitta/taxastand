raw <- data.frame(
  id = c("1", "2", "3", "4", "5", "1"),
  acc = c("1", "1", "3", "", "5", "1"),
  status = c(" Accepted", "SYNONYM", "accepted", "accepted", "accepted",
    "accepted"),
  name = c(
    "Polypodium vulgare", "Polypodium rotundatum", "Polypodium",
    "Polypodiaceae", "Asplenium nidus L.", "Polypodium vulgare"
  ),
  author = c("L.", "Willd.", "L.", "", "L.", "L."),
  rank = c("Species", "species", "GENUS", "family", "species", "SPECIES"),
  stringsAsFactors = FALSE
)
map <- c(
  taxonID = "id", acceptedNameUsageID = "acc", taxonomicStatus = "status",
  scientificName = "name", scientificNameAuthorship = "author",
  taxonRank = "rank"
)

test_that("ts_format_ref() maps columns, adds authors, drops higher ranks", {
  out <- ts_format_ref(raw, col_map = map)
  expect_s3_class(out, "data.frame")
  expect_identical(
    colnames(out),
    c("taxonID", "acceptedNameUsageID", "taxonomicStatus", "scientificName",
      "taxonRank")
  )
  # genus and family dropped; row 6 duplicates row 1 once tidied
  expect_identical(out$taxonID, c("1", "2", "5"))
  expect_identical(
    out$scientificName,
    c("Polypodium vulgare L.", "Polypodium rotundatum Willd.",
      "Asplenium nidus L.")
  )
  expect_identical(out$taxonomicStatus, c("accepted", "synonym", "accepted"))
  expect_identical(out$taxonRank, rep("species", 3))
})

test_that("an author already in the name is not added twice", {
  out <- ts_format_ref(raw, col_map = map)
  expect_identical(out$scientificName[3], "Asplenium nidus L.")
})

test_that("empty strings become NA", {
  raw2 <- raw
  raw2$rank <- NULL
  out <- ts_format_ref(raw2, col_map = map[names(map) != "taxonRank"])
  expect_true(is.na(out$acceptedNameUsageID[out$taxonID == "4"]))
})

test_that("only ranks above species are dropped, other ranks are kept", {
  x <- data.frame(
    taxonID = as.character(1:4), acceptedNameUsageID = NA_character_,
    taxonomicStatus = "accepted",
    scientificName = c("A b", "A b subsp. c", "A b nothovar. d", "A"),
    taxonRank = c("species", "nothosubspecies", NA, "subgenus"),
    stringsAsFactors = FALSE
  )
  out <- ts_format_ref(x)
  expect_identical(out$taxonID, c("1", "2", "3"))
  expect_identical(nrow(ts_format_ref(x, drop_ranks = NULL)), 4L)
  expect_identical(
    ts_format_ref(x, drop_ranks = "nothosubspecies")$taxonID,
    c("1", "3", "4")
  )
})

test_that("no taxonRank column means no rank filtering", {
  x <- data.frame(
    taxonID = c("1", "2"), acceptedNameUsageID = NA_character_,
    taxonomicStatus = "accepted", scientificName = c("A b", "A"),
    stringsAsFactors = FALSE
  )
  expect_identical(nrow(ts_format_ref(x)), 2L)
})

test_that("source is kept as an attribute", {
  src <- list(provider = "Example", version = "1")
  expect_identical(attr(ts_format_ref(raw, map, source = src), "ts_source"),
    src)
  expect_null(attr(ts_format_ref(raw, map), "ts_source"))
})

test_that("a mapped column replaces a column with the same Darwin Core name", {
  x <- cbind(raw, taxonID = c("a", "b", "c", "d", "e", "f"))
  expect_identical(ts_format_ref(x, map)$taxonID, c("1", "2", "5"))
})

test_that("the result works as a reference", {
  out <- ts_format_ref(raw, map)
  res <- ts_resolve_names("Polypodium rotundatum Willd.", out)
  expect_identical(res$resolved_name, "Polypodium vulgare L.")
  expect_s3_class(ts_optimize_ref(out), "ts_reference")
})

test_that("ts_format_ref() checks its input", {
  expect_error(ts_format_ref(1:3), "data.frame")
  expect_error(ts_format_ref(raw), "missing required columns")
  expect_error(
    ts_format_ref(raw, c(taxonID = "nope")), "not in `ref`"
  )
  expect_error(ts_format_ref(raw, c("id", "acc")), "named character vector")
  expect_error(ts_format_ref(raw, map, source = "x"))
})

test_that("hierarchy columns are kept, other columns are dropped", {
  x <- data.frame(
    taxonID = c("1", "2"), acceptedNameUsageID = c("1", "1"),
    taxonomicStatus = c("accepted", "synonym"),
    scientificName = c("Pteris vittata L.", "Ceratopteris vittata Foo"),
    family = c("Pteridaceae", NA), parentNameUsageID = c("9", NA),
    extra = c("a", "b"),
    stringsAsFactors = FALSE
  )
  res <- ts_format_ref(x)
  expect_identical(
    colnames(res),
    c(
      "taxonID", "acceptedNameUsageID", "taxonomicStatus", "scientificName",
      "family", "parentNameUsageID"
    )
  )
})

test_that("ts_subset_ref() works after ts_format_ref() for rank columns", {
  x <- data.frame(
    taxonID = c("1", "2", "3"), acceptedNameUsageID = c("1", "2", "1"),
    taxonomicStatus = c("accepted", "accepted", "synonym"),
    scientificName = c("Pteris vittata L.", "Equisetum arvense L.", "Foo bar"),
    family = c("Pteridaceae", "Equisetaceae", NA),
    stringsAsFactors = FALSE
  )
  res <- ts_subset_ref(ts_format_ref(x), "Pteridaceae")
  expect_identical(res$taxonID, c("1", "3"))
})

test_that("missing taxonIDs get made-up unique ones and resolve", {
  x <- data.frame(
    taxonID = c("A:1", NA, NA),
    acceptedNameUsageID = c("A:1", "A:1", "A:1"),
    taxonomicStatus = c("accepted", "synonym", "synonym"),
    scientificName = c("Foo bar L.", "Foo baz Willd.", "Foo baz Willd."),
    stringsAsFactors = FALSE
  )
  res <- ts_format_ref(x)
  # the duplicate synonym row was removed first
  expect_identical(nrow(res), 2L)
  expect_false(anyNA(res$taxonID))
  expect_identical(res$taxonID[1], "A:1")
  expect_identical(res$taxonID[2], "taxastand:A:1:Foo_baz_Willd.")
  expect_identical(
    ts_resolve_names("Foo baz Willd.", res)$resolved_name, "Foo bar L."
  )
})

test_that("keep_cols keeps extra columns, and errors if one is missing", {
  raw2 <- raw
  raw2$nomenclaturalStatus <- c("a", "b", "c", "d", "e", "a")
  raw2$notes <- "x"
  out <- ts_format_ref(raw2, col_map = map, keep_cols = "nomenclaturalStatus")
  expect_identical(
    colnames(out),
    c("taxonID", "acceptedNameUsageID", "taxonomicStatus", "scientificName",
      "taxonRank", "nomenclaturalStatus")
  )
  expect_identical(out$nomenclaturalStatus, c("a", "b", "e"))
  # not kept by default
  expect_false("nomenclaturalStatus" %in% colnames(ts_format_ref(raw2, map)))
  expect_error(
    ts_format_ref(raw, col_map = map, keep_cols = c("nope", "nada")),
    "keep_cols.*nope, nada"
  )
})

test_that("ts_load_ref() passes keep_cols on (also with taxon)", {
  f <- withr::local_tempfile(fileext = ".csv")
  write.csv(
    data.frame(
      taxonID = c("1", "2", "3"), acceptedNameUsageID = c("1", "1", "3"),
      taxonomicStatus = c("accepted", "synonym", "accepted"),
      scientificName = c(
        "Polypodium vulgare L.", "Polypodium rotundatum Willd.",
        "Asplenium nidus L."
      ),
      genus = c("Polypodium", "Polypodium", "Asplenium"),
      nomenclaturalStatus = c("valid", "illegitimate", "valid"),
      stringsAsFactors = FALSE
    ),
    f, row.names = FALSE
  )
  out <- ts_load_ref(file = f, keep_cols = "nomenclaturalStatus")
  expect_identical(out$nomenclaturalStatus, c("valid", "illegitimate", "valid"))
  out2 <- ts_load_ref(
    file = f, taxon = "Polypodium", rank = "genus",
    keep_cols = "nomenclaturalStatus"
  )
  expect_identical(out2$nomenclaturalStatus, c("valid", "illegitimate"))
})

test_that("ts_ranks_above_species() is exported and can be extended", {
  expect_true("ts_ranks_above_species" %in% getNamespaceExports("taxastand"))
  ranks <- c(ts_ranks_above_species(), "cultivar group")
  expect_true(all(c("genus", "family", "cultivar group") %in% ranks))
  x <- data.frame(
    taxonID = c("1", "2"), acceptedNameUsageID = c("1", "2"),
    taxonomicStatus = "accepted",
    scientificName = c("Foo bar", "Foo baz"),
    taxonRank = c("species", "cultivar group")
  )
  expect_identical(ts_format_ref(x, drop_ranks = ranks)$taxonID, "1")
})

test_that("made-up IDs do not depend on the other rows", {
  x <- data.frame(
    taxonID = c("1", NA, NA, "4"),
    acceptedNameUsageID = c("1", "1", "4", "4"),
    taxonomicStatus = c("accepted", "synonym", "synonym", "accepted"),
    scientificName = c("Foo bar L.", "Foo baz Willd.", "Foo qux Sw.", "Foo quux")
  )
  full <- ts_format_ref(x)
  part <- ts_format_ref(x[3:4, ])
  expect_identical(full$taxonID[full$scientificName == "Foo qux Sw."],
    part$taxonID[part$scientificName == "Foo qux Sw."]
  )
  expect_false(anyDuplicated(full$taxonID) > 0)
})

test_that("rows that would get the same made-up ID get a suffix", {
  x <- data.frame(
    taxonID = c(NA, NA), acceptedNameUsageID = c("1", "1"),
    taxonomicStatus = "synonym", scientificName = c("Foo bar", "Foo bar"),
    taxonRank = c("species", "variety")
  )
  res <- ts_format_ref(x)
  expect_identical(
    res$taxonID, c("taxastand:1:Foo_bar", "taxastand:1:Foo_bar-2")
  )
})

test_that("strip_year removes a trailing year, unless FALSE", {
  x <- data.frame(
    taxonID = c("1", "2"), acceptedNameUsageID = c("1", "1"),
    taxonomicStatus = c("accepted", "synonym"),
    scientificName = c("Foo bar", "Foo baz"),
    scientificNameAuthorship = c("L., 1753", "Willd., 1801a")
  )
  expect_identical(
    ts_format_ref(x)$scientificName, c("Foo bar L.", "Foo baz Willd.")
  )
  expect_identical(
    ts_format_ref(x, strip_year = FALSE)$scientificName,
    c("Foo bar L., 1753", "Foo baz Willd., 1801a")
  )
  expect_error(ts_format_ref(x, strip_year = "yes"), "strip_year")
})
