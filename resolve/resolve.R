# Helpers called from resolve.js (evaluated in webR after taxastand-src.R).
# The reference, queries and manual matches arrive as files written to the
# webR virtual file system.

load_reference <- function(path) {
  ref <- ts_load_ref(file = path)
  ts_optimize_ref(ref)
}

# Same rule as resolve.js uses for the R script it writes: unique, non-blank
read_queries <- function(path) {
  queries <- unique(readLines(path, encoding = "UTF-8"))
  queries[nzchar(trimws(queries))]
}

resolve_names <- function(path_queries, ref, max_dist = 3, closest_only = FALSE,
                          path_manual = NULL) {
  queries <- read_queries(path_queries)
  manual <- NULL
  if (!is.null(path_manual)) {
    manual <- utils::read.csv(
      path_manual, colClasses = "character", encoding = "UTF-8"
    )
    if (nrow(manual) == 0) manual <- NULL
  }
  ts_resolve_names(
    queries, ref, max_dist = max_dist, closest_only = closest_only,
    manual_match = manual
  )
}

write_resolved <- function(res, path) {
  utils::write.csv(res, path, row.names = FALSE, na = "")
}
