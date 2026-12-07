# A named source that was downloaded before can be used without the internet

mini_wfo <- test_path("fixtures", "mini-wfo.zip")
fetch_mini_wfo <- function(url, dest) {
  file.copy(mini_wfo, dest, overwrite = TRUE)
  invisible(dest)
}
no_internet <- function(...) stop("no internet", call. = FALSE)

# What Zenodo answers for the latest version of WFO
latest_wfo <- paste0(
  '{"created": "2026-06-22", "id": 222, "conceptrecid": "7460141", ',
  '"metadata": {"title": "WFO", "version": "2026-06"}, "files": []}'
)

# Download wfo 2026-06 into a new cache folder, with the internet "on"
download_wfo <- function(cache) {
  testthat::local_mocked_bindings(
    .ts_fetch_text = function(link, ...) latest_wfo,
    .ts_fetch = fetch_mini_wfo,
    .env = parent.frame()
  )
  suppressMessages(ts_load_ref(source = "wfo", cache_dir = cache))
}

test_that("an explicit version in the cache needs no internet", {
  cache <- withr::local_tempdir()
  first <- download_wfo(cache)
  expect_true(file.exists(file.path(cache, "taxastand-index.csv")))
  local_mocked_bindings(.ts_fetch_text = no_internet, .ts_fetch = no_internet)
  again <- suppressMessages(
    ts_load_ref(source = "wfo", version = "2026-06", cache_dir = cache)
  )
  expect_identical(again$taxonID, first$taxonID)
  expect_identical(attr(again, "ts_source")$version, "2026-06")
  # a version that was not downloaded does need it
  expect_error(
    ts_load_ref(source = "wfo", version = "2025-12", cache_dir = cache),
    "no internet"
  )
  # so does refresh = TRUE
  expect_error(
    ts_load_ref(
      source = "wfo", version = "2026-06", cache_dir = cache, refresh = TRUE
    ),
    "no internet"
  )
})

test_that("the latest version falls back to the cache when offline", {
  withr::local_options(taxastand.verbosity = "inform")
  cache <- withr::local_tempdir()
  first <- download_wfo(cache)
  local_mocked_bindings(.ts_fetch_text = no_internet, .ts_fetch = no_internet)
  expect_message(
    res <- ts_load_ref(source = "wfo", cache_dir = cache),
    "Using the cached version 2026-06"
  )
  expect_identical(res$taxonID, first$taxonID)
  # with an empty cache there is nothing to fall back to
  expect_error(
    ts_load_ref(source = "wfo", cache_dir = withr::local_tempdir()),
    "no internet"
  )
})

test_that("the newest cached version is used", {
  idx_dir <- withr::local_tempdir()
  for (v in c("2025-12", "2026-06", "2023-06")) {
    url <- paste0("https://example.org/", v, "/f.zip")
    file.create(.ts_cache_file(url, idx_dir))
    .ts_index_add(idx_dir, "wfo", v, url)
  }
  expect_identical(.ts_index_find(idx_dir, "wfo", NULL)$version, "2026-06")
  expect_identical(.ts_index_find(idx_dir, "wfo", "2023-06")$version, "2023-06")
  expect_null(.ts_index_find(idx_dir, "wfo", "1999-01"))
  expect_null(.ts_index_find(idx_dir, "itis", NULL))
})

test_that("a version whose file was deleted is not used", {
  cache <- withr::local_tempdir()
  download_wfo(cache)
  unlink(list.files(cache, pattern = "^[0-9a-f]{8}-", full.names = TRUE))
  expect_null(.ts_index_find(cache, "wfo", "2026-06"))
})

test_that("clearing the cache also removes the index", {
  cache <- withr::local_tempdir()
  download_wfo(cache)
  expect_true(file.exists(.ts_index_path(cache)))
  ts_clear_ref_cache(cache, ask = FALSE)
  expect_false(file.exists(.ts_index_path(cache)))
  expect_identical(nrow(ts_show_ref_cache(cache)), 0L)
})

test_that("the index is not listed as a download, and is recorded once", {
  cache <- withr::local_tempdir()
  download_wfo(cache)
  download_wfo(cache)
  expect_identical(nrow(ts_show_ref_cache(cache)), 1L)
  expect_identical(nrow(.ts_index_read(cache)), 1L)
  expect_identical(.ts_index_read(cache)$version, "2026-06")
})

test_that("an unreadable index is treated as empty", {
  cache <- withr::local_tempdir()
  writeLines("not,an,index\n1,2,3", .ts_index_path(cache))
  expect_identical(nrow(.ts_index_read(cache)), 0L)
  expect_null(.ts_index_find(cache, "wfo", NULL))
})

test_that("the upstream version of a taxadb source is kept in the index", {
  cache <- withr::local_tempdir()
  url <- "https://example.org/dwc_itis_part_0.parquet"
  file.create(.ts_cache_file(url, cache))
  .ts_index_add(cache, "itis", "2026", url, "2026-07-28")
  found <- .ts_index_find(cache, "itis", "2026")
  expect_identical(found$extra$upstream_version, "2026-07-28")
})
