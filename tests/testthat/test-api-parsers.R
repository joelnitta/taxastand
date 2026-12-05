# The parsers read Zenodo, GitHub and data.source.coop responses with regexes
# (no JSON parser). These tests run them on real responses saved in
# fixtures/api/ (trimmed: long text fields and file lists are removed, field
# order and whitespace are as served). The last tests check the live services.

api_fixture <- function(name) {
  paste(readLines(testthat::test_path("fixtures", "api", name), warn = FALSE),
    collapse = "\n"
  )
}

# serve fixtures instead of the network, by URL
serve_fixtures <- function(...) {
  files <- c(...)
  function(link, ...) {
    for (pattern in names(files)) {
      if (grepl(pattern, link, fixed = TRUE)) {
        return(api_fixture(files[[pattern]]))
      }
    }
    stop("unexpected URL: ", link, call. = FALSE)
  }
}

test_that("Zenodo parser reads the real 'latest' response", {
  recs <- .ts_zenodo_records(api_fixture("zenodo-wfo-latest.json"))
  expect_identical(nrow(recs), 1L)
  expect_identical(recs$id, "20782718")
  expect_identical(recs$version, "2026-06")
})

test_that("Zenodo parser reads the real list of versions", {
  recs <- .ts_zenodo_records(api_fixture("zenodo-wfo-versions.json"))
  expect_identical(nrow(recs), 16L)
  expect_identical(recs$version[1:3], c("2026-06", "2025-12", "2025-06"))
  expect_true("2022-12" %in% recs$version)
  expect_true(all(grepl("^[0-9]+$", recs$id)))
})

test_that("WFO versions and URLs come from the real responses", {
  local_mocked_bindings(.ts_fetch_text = serve_fixtures(
    "/versions/latest" = "zenodo-wfo-latest.json",
    "/versions?size" = "zenodo-wfo-versions.json"
  ))
  # only versions with the Darwin Core file (2022-12 on, and not deprecated)
  expect_identical(
    .ts_versions_wfo(),
    c(
      "2026-06", "2025-12", "2025-06", "2024-12", "2024-06", "2023-12",
      "2023-06", "2022-12"
    )
  )
  latest <- .ts_resolve_wfo(NULL)
  expect_identical(latest$version, "2026-06")
  expect_match(latest$url, "records/20782718/files/_DwC_backbone_R.zip")
  expect_identical(.ts_resolve_wfo("2024-12")$version, "2024-12")
})

test_that("PPG versions and latest release come from the real responses", {
  local_mocked_bindings(.ts_fetch_text = serve_fixtures(
    "releases/latest" = "github-ppg-latest.json",
    "releases?per_page" = "github-ppg-releases.json"
  ))
  versions <- .ts_versions_ppg()
  expect_length(versions, 13L)
  expect_true(all(grepl("^v[0-9]", versions)))
  expect_identical(.ts_resolve_ppg(NULL)$version, versions[1])
})

test_that("taxadb listing and manifests are read from real responses", {
  .ts_state$taxadb_manifests <- NULL
  withr::defer(.ts_state$taxadb_manifests <- NULL)
  local_mocked_bindings(.ts_fetch_text = serve_fixtures(
    "list-type=2" = "taxadb-listing.xml",
    "/2026/manifest.csv" = "taxadb-manifest-2026.csv",
    "/22.12/manifest.csv" = "taxadb-manifest-22.12.csv"
  ))
  manifests <- .ts_taxadb_manifests(refresh = TRUE)
  expect_named(manifests, c("2026", "22.12")) # newest first
  expect_true(
    all(c("provider", "schema", "parts") %in% colnames(manifests[[1]]))
  )
  # 22.12 is split into many files, so only the single-file snapshot is offered
  expect_identical(.ts_versions_taxadb("col"), "2026")
  res <- .ts_resolve_taxadb("col", NULL)
  expect_identical(res$version, "2026")
  expect_match(res$url, "taxadb/2026/dwc_col_part_0.parquet", fixed = TRUE)
})

# Live checks: the services may change their format. They run only when
# TAXASTAND_LIVE_TESTS=true (see .github/workflows/live-checks.yaml, which runs
# them every week), so a network problem never fails a check.
skip_live <- function(...) {
  testthat::skip_if_not(
    identical(Sys.getenv("TAXASTAND_LIVE_TESTS"), "true"),
    "Live checks run only when TAXASTAND_LIVE_TESTS=true"
  )
  testthat::skip_if_offline(...)
}

test_that("live: WFO versions can still be read from Zenodo", {
  skip_live("zenodo.org")
  versions <- .ts_versions_wfo()
  expect_gte(length(versions), 8L)
  expect_true(all(grepl("^[0-9]{4}-[0-9]{2}$", versions)))
  expect_true("2022-12" %in% versions)
})

test_that("live: PPG releases can still be read from GitHub", {
  skip_live("api.github.com")
  versions <- .ts_versions_ppg()
  expect_gte(length(versions), 1L)
  expect_true(all(grepl("^v[0-9]", versions)))
  expect_true(.ts_resolve_ppg(NULL)$version %in% versions)
})

test_that("live: taxadb snapshots can still be read from data.source.coop", {
  skip_live("data.source.coop")
  manifests <- .ts_taxadb_manifests(refresh = TRUE)
  withr::defer(.ts_state$taxadb_manifests <- NULL)
  expect_gte(length(manifests), 1L)
  expect_gt(length(.ts_versions_taxadb("itis")), 0L)
})

test_that("live: the latest version of each source has a file to download", {
  skip_live()
  withr::defer(.ts_state$taxadb_manifests <- NULL)
  .ts_state$taxadb_manifests <- NULL
  for (id in names(.ts_sources())) {
    resolved <- .ts_sources()[[id]]$resolve(NULL)
    headers <- tryCatch(
      curlGetHeaders(resolved$url, redirect = TRUE),
      error = function(e) conditionMessage(e)
    )
    status <- attr(headers, "status")
    expect_identical(status, 200L, label = paste0(id, ": ", resolved$url))
  }
})
